{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- | This module defines the schema aspect of the default implementation of
-- aggregation predicates.
module Hasura.GraphQL.Schema.BoolExp.AggregationPredicates
  ( defaultAggregationPredicatesParser,

    -- * Data types describing aggregation functions supported by a backend
    FunctionSignature (..),
    ArgumentsSignature (..),
    ArgumentSignature (..),
  )
where

import Data.Functor.Compose
import Data.Has (getter)
import Data.List.NonEmpty qualified as NE
import Data.Text.Casing qualified as C
import Hasura.GraphQL.Parser qualified as P
import Hasura.GraphQL.Schema.Backend
import Hasura.GraphQL.Schema.BoolExp
import Hasura.GraphQL.Schema.Common
import Hasura.GraphQL.Schema.Parser
  ( InputFieldsParser,
    Kind (..),
    Parser,
    memoizeOn,
  )
import Hasura.GraphQL.Schema.Table
import Hasura.GraphQL.Schema.Typename (MkTypename (..))
import Hasura.Name qualified as Name
import Hasura.Prelude
import Hasura.RQL.IR qualified as IR
import Hasura.RQL.IR.BoolExp.AggregationPredicates
import Hasura.RQL.IR.Value
import Hasura.RQL.Types.Backend qualified as B
import Hasura.RQL.Types.BackendType (BackendType)
import Hasura.RQL.Types.Column
import Hasura.RQL.Types.Common (relNameToTxt)
import Hasura.RQL.Types.NamingCase
import Hasura.RQL.Types.Relationships.Local
import Hasura.RQL.Types.Schema.Options (IncludeAggregationPredicates (..))
import Hasura.RQL.Types.Schema.Options qualified as Options
import Hasura.RQL.Types.SchemaCache hiding (askTableInfo)
import Hasura.RQL.Types.Source (SourceInfo (..))
import Hasura.RQL.Types.SourceCustomization
import Hasura.Table.Cache
import Language.GraphQL.Draft.Syntax qualified as G

-- | This function is meant to serve as the default schema for Aggregation
-- Predicates represented in the IR by the type
-- 'Hasura.RQL.IR.BoolExp.AggregationPredicates.AggregationPredicates'.
defaultAggregationPredicatesParser ::
  forall b r m.
  ( MonadBuildSchema b r m,
    AggregationPredicatesSchema b
  ) =>
  [FunctionSignature b] ->
  TableInfo b ->
  SchemaT r m (Maybe (InputFieldsParser [AggregationPredicatesImplementation b (UnpreparedValue b)]))
defaultAggregationPredicatesParser aggFns ti = runMaybeT do
  sourceInfo :: SourceInfo b <- asks getter
  let customization = _siCustomization sourceInfo
      tCase = _rscNamingConvention customization
  -- Before the September 2023 naming convention changes the source's type name
  -- customization was not applied to the aggregation predicate types, which
  -- let two sources with distinct prefixes clash on the same bare type name.
  -- Prefixing them is a change to the names of existing types, so it is opt-in.
  namingConventionSep2023 <- retrieve Options.soNamingConventionSep2023
  let mkTypename = case namingConventionSep2023 of
        Options.EnableNamingConventionSep2023 -> runMkTypename $ _rscTypeNames customization
        Options.DisableNamingConventionSep2023 -> id
  -- Check in schema options whether we should include aggregation predicates
  include <- retrieve Options.soIncludeAggregationPredicates
  case include of
    IncludeAggregationPredicates -> return ()
    Don'tIncludeAggregationPredicates -> fails $ return Nothing

  arrayRelationships <- fails $ return $ nonEmpty $ tableArrayRelationships ti
  aggregationFunctions <- fails $ return $ nonEmpty aggFns
  roleName <- retrieve scRole

  collectOptionalFieldsNE
    . succeedingBranchesNE
    $ arrayRelationships
    <&> \rel -> do
      case riTarget rel of
        RelTargetNativeQuery _ -> hoistMaybe Nothing -- aggregations across native queries not implemented yet
        RelTargetTable relTableName -> do
          relTable <- askTableInfo relTableName
          selectPermissions <- hoistMaybe $ tableSelectPermissions roleName relTable
          guard $ spiAllowAgg selectPermissions
          let rowPermissions = fmap partialSQLExpToUnpreparedValue <$> spiFilter selectPermissions
          relGqlName <- textToName $ relNameToTxt $ riName rel
          typeGqlName <- mkTableAggregateBoolExpTypeName <$> getTableIdentifierName relTable

          -- We only make a field for aggregations over a relation if at least
          -- some aggregation predicates are callable.
          --
          -- The input object only depends on the target table, so it is built
          -- once per table; see Note [Sharing aggregation predicate objects].
          predicatesObject <-
            MaybeT
              $ memoizeOn 'defaultAggregationPredicatesParser (_siName sourceInfo, relTableName)
              $ runMaybeT
              $ relAggregateObject typeGqlName tCase mkTypename
              -- We only return an InputFieldsParser for aggregation predicates,
              -- if we parse at least one aggregation predicate
              <$> (collectOptionalFieldsNE . succeedingBranchesNE)
                ( aggregationFunctions <&> \FunctionSignature {..} -> do
                    let relFunGqlName = mkRelationFunctionIdentifier typeGqlName fnGQLName
                    aggPredicateField fnGQLName typeGqlName tCase mkTypename <$> unfuse do
                      aggPredArguments <-
                        -- We only include an aggregation predicate if we are able to
                        -- access columns all its arguments. This might fail due to
                        -- permissions or due to no columns of suitable types
                        -- existing on the table.
                        case fnArguments of
                          ArgumentsStar ->
                            maybe AggregationPredicateArgumentsStar AggregationPredicateArguments
                              . nonEmpty
                              <$> fuse (fieldOptionalDefault Name._arguments Nothing [] . P.list <$> fails (tableSelectColumnsEnum relTable))
                          SingleArgument typ ->
                            AggregationPredicateArguments
                              . (NE.:| [])
                              <$> fuse
                                ( P.field Name._arguments Nothing
                                    <$> fails (tableSelectColumnsPredEnum (== (ColumnScalar typ)) relFunGqlName relTable)
                                )
                          Arguments args ->
                            AggregationPredicateArguments
                              <$> fuse
                                ( P.field Name._arguments Nothing
                                    . P.object (mkTypename $ applyFieldNameCaseIdentifier tCase (mkRelationFunctionArgumentsFieldName typeGqlName fnGQLName)) Nothing
                                    <$> collectFieldsNE
                                      ( args `for` \ArgumentSignature {..} ->
                                          P.field argName Nothing <$> fails (tableSelectColumnsPredEnum (== (ColumnScalar argType)) relFunGqlName relTable)
                                      )
                                )

                      aggPredDistinct <- fuse $ return $ fieldOptionalDefault Name._distinct Nothing False P.boolean
                      let aggPredFunctionName = fnName
                      aggPredPredicate <- fuse $ P.field Name._predicate Nothing <$> lift (comparisonExps @b (ColumnScalar fnReturnType))
                      aggPredFilter <- fuse $ P.fieldOptional Name._filter Nothing <$> lift (tableBoolExp relTable)
                      pure $ AggregationPredicate {..}
                )
          pure $ relAggregateField rel (C.fromCustomName relGqlName) tCase rowPermissions predicatesObject
  where
    -- Input field of the aggregation predicates for one array relation.
    relAggregateField ::
      RelInfo b ->
      C.GQLNameIdentifier ->
      NamingCase ->
      (IR.AnnBoolExp b (UnpreparedValue b)) ->
      Parser 'Input (AggregationPredicate b (UnpreparedValue b)) ->
      (InputFieldsParser (Maybe (AggregationPredicatesImplementation b (UnpreparedValue b))))
    relAggregateField rel relGqlName tCase rowPermissions =
      P.fieldOptional (applyFieldNameCaseIdentifier tCase (mkTableAggregateTypeName relGqlName)) Nothing
        . fmap (AggregationPredicatesImplementation rel rowPermissions)

    -- Input object of the aggregation predicates over one table.
    relAggregateObject ::
      C.GQLNameIdentifier ->
      NamingCase ->
      (G.Name -> G.Name) ->
      (InputFieldsParser [AggregationPredicate b (UnpreparedValue b)]) ->
      Parser 'Input (AggregationPredicate b (UnpreparedValue b))
    relAggregateObject typeGqlName tCase mkTypename =
      P.object (mkTypename $ applyTypeNameCaseIdentifier tCase typeGqlName) Nothing
        . ( `P.bindFields`
              \case
                [predicate] -> pure predicate
                _ -> P.parseError "exactly one predicate should be specified"
          )

    -- Input field for a single aggregation predicate.
    aggPredicateField ::
      G.Name ->
      C.GQLNameIdentifier ->
      NamingCase ->
      (G.Name -> G.Name) ->
      InputFieldsParser (AggregationPredicate b (UnpreparedValue b)) ->
      InputFieldsParser (Maybe (AggregationPredicate b (UnpreparedValue b)))
    aggPredicateField fnGQLName typeGqlName tCase mkTypename =
      P.fieldOptional fnGQLName Nothing . P.object (mkTypename $ applyFieldNameCaseIdentifier tCase (typeGqlName <> C.fromCustomName fnGQLName)) Nothing

    -- Collect all non-failing branches of optional field parsers.
    -- Fails only when all branches fail.
    -- buildAnyOptionalFields ::
    --   Applicative f =>
    --   NonEmpty (MaybeT f (InputFieldsParser (Maybe c))) ->
    --   MaybeT f (InputFieldsParser [c])
    -- buildAnyOptionalFields = fmap collectOptionalFields . succeedingBranchesNE
    --   where

    -- Collect all the non-failed branches, failing if all branches failed.
    succeedingBranchesNE :: forall f a. (Applicative f) => NonEmpty (MaybeT f a) -> MaybeT f (NonEmpty a)
    succeedingBranchesNE xs = MaybeT $ NE.nonEmpty . catMaybes . NE.toList <$> traverse runMaybeT xs

    -- Collect a non-empty list of input field parsers into one input field
    -- parser parsing a non-empty list of the specified values.
    collectFieldsNE ::
      (Functor f) =>
      MaybeT f (NonEmpty (InputFieldsParser c)) ->
      MaybeT f (InputFieldsParser (NonEmpty c))
    collectFieldsNE = fmap sequenceA

    -- Collect a non-empty list of optional input field parsers into one input field
    -- parser parsing a list of the specified values.
    collectOptionalFieldsNE ::
      (Functor f) =>
      MaybeT f (NonEmpty (InputFieldsParser (Maybe a))) ->
      MaybeT f (InputFieldsParser [a])
    collectOptionalFieldsNE = fmap $ fmap catMaybes . P.sequenceInputFields . NE.toList

    -- Mark a computation as potentially failing.
    fails :: f (Maybe a) -> MaybeT f a
    fails = MaybeT

    -- Compose our monad with InputFieldsParser into one fused Applicative that
    -- acts on the parsed values directly.
    fuse :: MaybeT f (InputFieldsParser a) -> Compose (MaybeT f) InputFieldsParser a
    fuse = Compose

    -- The inverse of 'fuse'.
    unfuse :: Compose (MaybeT f) InputFieldsParser a -> MaybeT f (InputFieldsParser a)
    unfuse = getCompose

    -- Optional input field with a default value when the field is elided or null.
    fieldOptionalDefault ::
      forall k a. ('Input P.<: k) => G.Name -> Maybe G.Description -> a -> Parser k a -> InputFieldsParser a
    fieldOptionalDefault n d a p = fromMaybe a <$> P.fieldOptional n d p

{- Note [Sharing aggregation predicate objects]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For every array relationship @rel@ from a table @s@ to a table @t@, the
@s_bool_exp@ input object gets a field @rel_aggregate: t_aggregate_bool_exp@. The input
object @t_aggregate_bool_exp@ (with @count@, @bool_and@, ... and their
arguments, @filter@ and @predicate@) only depends on @t@: the relationship
and the row permissions of @t@ only matter for the value the field parses
to, which 'relAggregateField' adds with 'fmap' outside the object.

So the object is memoized per source and target table. Without that it was
built and kept once per array relationship pointing at @t@ (dozens of times
for a table that many tables point at), and type collection then had to
compare all those copies of the same type.
-}

data FunctionSignature (b :: BackendType) = FunctionSignature
  { fnName :: Text,
    fnGQLName :: G.Name,
    fnArguments :: ArgumentsSignature b,
    fnReturnType :: B.ScalarType b
  }

data ArgumentsSignature (b :: BackendType)
  = ArgumentsStar
  | SingleArgument (B.ScalarType b)
  | Arguments (NonEmpty (ArgumentSignature b))

data ArgumentSignature (b :: BackendType) = ArgumentSignature
  { argType :: B.ScalarType b,
    argName :: G.Name
  }
