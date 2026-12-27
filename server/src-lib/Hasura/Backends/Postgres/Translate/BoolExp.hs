{-# LANGUAGE PartialTypeSignatures #-}

-- | Postgres Translate BoolExp
--
-- Convert IR boolean expressions to Postgres-specific SQL expressions.
module Hasura.Backends.Postgres.Translate.BoolExp
  ( toSQLBoolExp,
    withRedactionExp,
    RemotePermissionFetcher (..),
    remotePermissionFetcherFor,
    rejectRemotePermissionFetch,
  )
where

import Data.HashMap.Strict qualified as HashMap
import Data.Text.Extended (ToTxt, toTxt)
import Hasura.Authentication.User (UserInfo (..))
import Hasura.Backends.Postgres.SQL.DML qualified as S
import Hasura.Backends.Postgres.SQL.Types hiding (TableName)
import Hasura.Backends.Postgres.Types.BoolExp
import Hasura.Backends.Postgres.Types.Column (unsafePGColumnToBackend)
import Hasura.Backends.Postgres.Types.Function (onArgumentExp)
import Hasura.Base.Error (Code (NotSupported), QErr, throw400)
import Hasura.Function.Cache
import Hasura.Prelude
import Hasura.RQL.IR.BoolExp
import Hasura.RQL.IR.BoolExp.AggregationPredicates (AggregationPredicate (..), AggregationPredicateArguments (..), AggregationPredicatesImplementation (..))
import Hasura.RQL.IR.BoolExp.RemoteRelationshipPredicate
import Hasura.RQL.Types.Backend
import Hasura.RQL.Types.BackendType
import Hasura.RQL.Types.Column
import Hasura.RQL.Types.Common
import Hasura.RQL.Types.Relationships.Local
import Hasura.SQL.AnyBackend qualified as AB
import Hasura.SQL.Types
import Hasura.Table.Cache ()

-- This convoluted expression instead of col = val
-- to handle the case of col : null
equalsBoolExpBuilder :: SQLExpression ('Postgres pgKind) -> SQLExpression ('Postgres pgKind) -> S.BoolExp
equalsBoolExpBuilder qualColExp rhsExp =
  S.BEBin
    S.OrOp
    (S.BECompare S.SEQ qualColExp rhsExp)
    ( S.BEBin
        S.AndOp
        (S.BENull qualColExp)
        (S.BENull rhsExp)
    )

notEqualsBoolExpBuilder :: SQLExpression ('Postgres pgKind) -> SQLExpression ('Postgres pgKind) -> S.BoolExp
notEqualsBoolExpBuilder qualColExp rhsExp =
  S.BEBin
    S.OrOp
    (S.BECompare S.SNE qualColExp rhsExp)
    ( S.BEBin
        S.AndOp
        (S.BENotNull qualColExp)
        (S.BENull rhsExp)
    )

-- | Translate an IR boolean expression to an SQL boolean expression. References
-- to columns etc are relative to the given 'rootReference'.
toSQLBoolExp ::
  forall pgKind m.
  (Backend ('Postgres pgKind), MonadIO m, MonadError QErr m) =>
  RemotePermissionFetcher ->
  -- | The name of the tabular value in query scope that the boolean expression
  -- applies to
  S.Qual ->
  -- | The boolean expression to translate
  AnnBoolExpSQL ('Postgres pgKind) ->
  m S.BoolExp
toSQLBoolExp remotePermFetcher rootReference e =
  evalStateT
    ( runReaderT
        (unBoolExpM (translateBoolExp remotePermFetcher e))
        initialCtx
    )
    0
  where
    initialCtx =
      BoolExpCtx
        { currTableReference = rootReference,
          rootReference = rootReference
        }

-- | How SQL generation resolves a remote relationship permission predicate
-- ('AVRemoteRelationship') to the remote column values that it compares
-- against. These values end up baked into the generated SQL as literals, so
-- whether fetching them is acceptable depends on how that SQL will be used:
--
--   * 'remotePermissionFetcherFor': fetch the values using the user's session.
--     Fine for queries and mutations, whose SQL is generated per request.
--   * 'rejectRemotePermissionFetch': refuse. Used for subscriptions, whose SQL
--     is generated once and re-run on every poll.
--
-- This is the only way that SQL generation can resolve a remote relationship
-- permission, so the caller's choice applies wherever in the IR the predicate
-- appears. See Note [Remote relationship permissions in subscriptions] in
-- "Hasura.Backends.Postgres.Execute.Subscription".
newtype RemotePermissionFetcher = RemotePermissionFetcher
  { fetchRemotePermissionValues ::
      forall m field.
      (MonadIO m, MonadError QErr m) =>
      AB.AnyBackend (RemoteRelRHSFetchInfo field) ->
      m [Text]
  }

-- | Fetch remote relationship permission values from the remote source, using
-- the given user's session variables.
remotePermissionFetcherFor :: UserInfo -> RemotePermissionFetcher
remotePermissionFetcherFor userInfo = RemotePermissionFetcher \rhsFetchInfo ->
  AB.dispatchAnyBackend @Backend rhsFetchInfo \((RemoteRelRHSFetchInfo (colType, col) tableName filterExp sourceName sourceConfig) :: RemoteRelRHSFetchInfo f b) ->
    getColVals @b
      (_uiSession userInfo)
      sourceName
      sourceConfig
      tableName
      (colType, col)
      (rrrfweColumnFieldName filterExp, rrrfweBoolExp filterExp)

-- | Reject any remote relationship permission predicate with a @not-supported@
-- error. See Note [Remote relationship permissions in subscriptions] in
-- "Hasura.Backends.Postgres.Execute.Subscription".
rejectRemotePermissionFetch :: RemotePermissionFetcher
rejectRemotePermissionFetch = RemotePermissionFetcher \_ ->
  throw400 NotSupported "subscriptions on this field is not supported"

-- | The table context of boolean expression translation. This is used to
-- resolve references to fields, as those may refer to the so-called 'root
-- table' (identified by a '$'-sign in the expression input syntax) or the
-- 'current' table.
data BoolExpCtx = BoolExpCtx
  { -- | Reference to the current tabular value.
    currTableReference :: S.Qual,
    -- | Reference to the root tabular value.
    rootReference :: S.Qual
  }

-- | The monad that carries the translation of boolean expressions. This
-- supports the generation of fresh names for aliasing sub-expressions and
-- maintains the table context of the expressions being translated.
newtype BoolExpM m a = BoolExpM {unBoolExpM :: ReaderT BoolExpCtx (StateT Word64 m) a}
  deriving (Functor, Applicative, Monad, MonadReader BoolExpCtx, MonadState Word64)

instance MonadTrans BoolExpM where
  lift = BoolExpM . lift . lift

-- | Translate a 'GBoolExp' with annotated SQLExpressions in the leaves into a
-- bare SQL Boolean Expression.
translateBoolExp ::
  forall pgKind m.
  (Backend ('Postgres pgKind), MonadIO m, MonadError QErr m) =>
  RemotePermissionFetcher ->
  AnnBoolExpSQL ('Postgres pgKind) ->
  BoolExpM m S.BoolExp
translateBoolExp remotePermFetcher = \case
  BoolAnd bes -> do
    sqlBExps <- mapM (translateBoolExp remotePermFetcher) bes
    return $ sqlAnd sqlBExps
  BoolOr bes -> do
    sqlBExps <- mapM (translateBoolExp remotePermFetcher) bes
    return $ foldr (S.BEBin S.OrOp) (S.BELit False) sqlBExps
  BoolNot notExp -> S.BENot <$> translateBoolExp remotePermFetcher notExp
  BoolExists (GExists currTableReference wh) -> do
    fresh <- state \identifier -> (identifier, identifier + 1)

    let alias :: S.TableAlias
        alias = S.toTableAlias (Identifier ("_exists_table_" <> tshow fresh))

        identifier :: TableIdentifier
        identifier = S.tableAliasToIdentifier alias

    whereExp <- withCurrentTable (S.QualifiedIdentifier identifier Nothing) (translateBoolExp remotePermFetcher wh)
    return $ S.mkExists (S.FISimple currTableReference (Just alias)) whereExp
  BoolField boolExp -> case boolExp of
    AVColumn colInfo redactionExp opExps -> do
      BoolExpCtx {rootReference, currTableReference} <- ask
      let colFld = fromCol @('Postgres pgKind) $ ciColumn colInfo
      bExps <- traverse (lift . mkFieldCompExp rootReference currTableReference redactionExp (LColumn colFld) remotePermFetcher) opExps
      return $ sqlAnd bExps
    AVRelationship
      (RelInfo {riTarget = RelTargetNativeQuery _})
      _ -> error "translateBoolExp RelTargetNativeQuery"
    AVRelationship
      (RelInfo {riMapping = colMapping, riTarget = RelTargetTable relTN})
      RelationshipFilters
        { rfTargetTablePermissions,
          rfFilter
        } -> do
        -- Convert the where clause on the relationship
        relTNAlias <- S.toTableAlias <$> freshIdentifier relTN
        let relTNIdentifier = S.tableAliasToIdentifier relTNAlias
            relTNQual = S.QualifiedIdentifier relTNIdentifier Nothing

        -- '$' references in permissions of the relationship target table refer to that table, so we
        -- reset both here.
        permBoolExp <-
          local
            ( \e ->
                e
                  { currTableReference = relTNQual,
                    rootReference = relTNQual
                  }
            )
            (translateBoolExp remotePermFetcher rfTargetTablePermissions)
        annRelBoolExp <- withCurrentTable relTNQual (translateBoolExp remotePermFetcher rfFilter)
        tableRelExp <- translateTableRelationship colMapping relTNIdentifier
        let innerBoolExp = S.BEBin S.AndOp tableRelExp (S.BEBin S.AndOp permBoolExp annRelBoolExp)
        return $ S.mkExists (S.FISimple relTN $ Just $ relTNAlias) innerBoolExp
    AVComputedField (AnnComputedFieldBoolExp _ _ function sessionArgPresence cfBoolExp) -> do
      case cfBoolExp of
        CFBEScalar redactionExp opExps -> do
          BoolExpCtx {rootReference, currTableReference} <- ask
          -- Convert the where clause on scalar computed field
          bExps <- traverse (lift . mkFieldCompExp rootReference currTableReference redactionExp (LComputedField function sessionArgPresence) remotePermFetcher) opExps
          pure $ sqlAnd bExps
        -- NOTE: this mostly mirrors the AVRelationship case above
        CFBETable _ RelationshipFilters { rfTargetTablePermissions, rfFilter } -> do
          -- Convert the where clause on table computed field, mirroring AVRelationship:
          -- AND the returning table's row permission filter into the EXISTS subquery.
          BoolExpCtx {currTableReference} <- ask
          functionAlias <- S.toTableAlias <$> freshIdentifier function
          let functionIdentifier = S.tableAliasToIdentifier functionAlias
              functionQual = S.QualifiedIdentifier functionIdentifier Nothing
              functionExp =
                mkComputedFieldFunctionExp currTableReference function sessionArgPresence
                  $ Just
                  $ functionAlias
          permBoolExp <-
            local
              (\e -> e {currTableReference = functionQual, rootReference = functionQual})
              (translateBoolExp remotePermFetcher rfTargetTablePermissions)
          annBoolExp <- withCurrentTable functionQual (translateBoolExp remotePermFetcher rfFilter)
          pure $ S.mkExists (S.FIFunc functionExp) (S.BEBin S.AndOp permBoolExp annBoolExp)
    AVAggregationPredicates aggPreds -> translateAVAggregationPredicates remotePermFetcher aggPreds
    AVRemoteRelationship (RemoteRelPermBoolExp _rawRelBoolExp (lhsCol, lhsColType) rhsFetchInfo) -> do
      {-
        The permission is the following:

        relName : {
          remoteFieldName : {
            _eq : remoteFieldEqExp
          }
        }

        Now, we need to do the following steps:
        Step 1: get the data by running the query:
          SELECT <target_field_name> FROM <target_table_name> WHERE <remoteFieldName> = <remoteFieldEqExp>
        Step 2: Make a IN statement:
          <origin_field_name> IN (<data from step 3>)
      -}
      -- NOTE: the values fetched here are baked into the generated SQL as
      -- literals, so the caller decides (via the 'RemotePermissionFetcher')
      -- whether that's acceptable. Subscriptions, whose SQL is generated once
      -- and re-run on every poll, refuse. See Note [Remote relationship
      -- permissions in subscriptions] in "Hasura.Backends.Postgres.Execute.Subscription".
      let colFld = fromCol @('Postgres pgKind) $ lhsCol
      result <- lift $ fetchRemotePermissionValues remotePermFetcher rhsFetchInfo
      -- The values are compared against the LHS (origin) Postgres column via the
      -- generated `<lhsCol> IN (...)`, so annotate the literals with the LHS
      -- column's Postgres type. Using the RHS column's scalar type here breaks
      -- cross-backend remote relationships (e.g. Postgres -> Data Connector),
      -- where that scalar type name (e.g. "number") is not a valid Postgres type
      -- and `textToPGScalarType` yields `PGUnknown`, producing invalid casts
      -- like `'1'::number` (Zendesk #15062). The LHS column is always Postgres
      -- here, so its type is always valid, and for same-source (PG -> PG) remote
      -- relationships it matches the column the values are actually compared to.
      let typeAnn = S.mkTypeAnn (CollectableTypeScalar (unsafePGColumnToBackend lhsColType))
          lookupLst =
            if null result
              then [S.SENull]
              else fmap ((`S.SETyAnn` typeAnn) . S.SELit) result
      pure $ S.BEIN (S.SEIdentifier (Identifier (toTxt colFld))) (lookupLst)

-- | Call a given translation action recursively using the given identifier for the 'current' table.
withCurrentTable :: forall m a. (Monad m) => S.Qual -> BoolExpM m a -> BoolExpM m a
withCurrentTable curr = local (\e -> e {currTableReference = curr})

-- | Draw a fresh identifier intended to alias the given object.
freshIdentifier :: forall a m. (ToTxt a, Monad m) => QualifiedObject a -> BoolExpM m Identifier
freshIdentifier obj = do
  curVarNum <- get
  put $ curVarNum + 1
  let newIdentifier =
        Identifier
          $ "_be_"
          <> tshow curVarNum
          <> "_"
          <> snakeCaseQualifiedObject obj
  return newIdentifier

identifierWithSuffix :: (ToTxt a) => QualifiedObject a -> Text -> Identifier
identifierWithSuffix relTableName name =
  Identifier (snakeCaseQualifiedObject relTableName <> "_" <> name)

-- | Given a GraphQL aggregation filter of the form:
-- > { where: {<table>_aggregate: {<aggregate_field>: {<bool_op>: <value>} } } }
--
-- Produces SQL of the form:
-- > EXISTS (
-- >   SELECT
-- >     1
-- >     FROM
-- >       (
-- >         SELECT
-- >           <aggregate_function> AS <aggregate_function_alias> -- Note: we can have multiple aggregate expressions here
-- >         FROM
-- >           <array_relationship_table> AS <array_relationship_table_alias>
-- >         WHERE
-- >           <relationship_table_key>
-- >             AND <row_permissions>
-- >             AND <filters>
-- >       ) AS "_sub"
-- >    WHERE
-- >      "_sub".<aggregate_function_alias> <bool_op> <value>
-- > )
translateAVAggregationPredicates ::
  forall pgKind m.
  (Backend ('Postgres pgKind), MonadIO m, MonadError QErr m) =>
  RemotePermissionFetcher ->
  AggregationPredicatesImplementation ('Postgres pgKind) (SQLExpression ('Postgres pgKind)) ->
  BoolExpM m S.BoolExp
translateAVAggregationPredicates
  remotePermFetcher
  api@(AggregationPredicatesImplementation (RelInfo {riTarget = RelTargetTable relTableName, riMapping = colMapping}) _rowPermissions predicate) = do
    -- e.g. __be_0_<schema>_<table_name>
    relTableNameAlias <- S.toTableAlias <$> freshIdentifier relTableName
    let relTableNameIdentifier = S.tableAliasToIdentifier relTableNameAlias
    tableRelExp <- translateTableRelationship colMapping relTableNameIdentifier
    let subselectAlias = S.mkTableAlias "_sub"
        subselectIdentifier = S.tableAliasToIdentifier subselectAlias
        relTable = S.QualifiedIdentifier relTableNameIdentifier Nothing
    subselect <-
      local
        (\e -> e {currTableReference = relTable, rootReference = relTable})
        $ translateAggPredsSubselect remotePermFetcher subselectAlias relTableNameAlias tableRelExp api
    outerWhereFrag <- translateAggPredBoolExp relTableName subselectIdentifier remotePermFetcher predicate
    pure $ S.mkExists subselect outerWhereFrag
translateAVAggregationPredicates _remotePermFetcher (AggregationPredicatesImplementation (RelInfo {riTarget = RelTargetNativeQuery _}) _rowPermissions _predicate) =
  error "translateAVAggregationPredicates RelTargetNativeQuery"

translateAggPredBoolExp ::
  forall pgKind m.
  (Backend ('Postgres pgKind), MonadIO m, MonadError QErr m) =>
  TableName ('Postgres pgKind) ->
  TableIdentifier ->
  RemotePermissionFetcher ->
  AggregationPredicate ('Postgres pgKind) S.SQLExp ->
  BoolExpM m S.BoolExp
translateAggPredBoolExp
  relTableName
  subselectIdentifier
  remotePermFetcher
  (AggregationPredicate {aggPredFunctionName, aggPredPredicate}) = do
    BoolExpCtx {rootReference} <- ask
    let (Identifier aggAlias) = identifierWithSuffix relTableName aggPredFunctionName
    boolExps <-
      traverse
        (lift . mkFieldCompExp rootReference (S.QualifiedIdentifier subselectIdentifier Nothing) NoRedaction (LColumn (FieldName aggAlias)) remotePermFetcher)
        aggPredPredicate
    pure $ S.simplifyBoolExp $ sqlAnd boolExps

translateAggPredsSubselect ::
  forall pgKind m.
  (Backend ('Postgres pgKind), MonadIO m, MonadError QErr m) =>
  RemotePermissionFetcher ->
  S.TableAlias ->
  S.TableAlias ->
  S.BoolExp ->
  AggregationPredicatesImplementation ('Postgres pgKind) S.SQLExp ->
  BoolExpM m S.FromItem
translateAggPredsSubselect
  _remotePermFetcher
  _subselectAlias
  _relTableNameAlias
  _tableRelExp
  ( AggregationPredicatesImplementation
      RelInfo {riTarget = RelTargetNativeQuery _}
      _rowPermissions
      _predicate
    ) = error "translateAggPredsSubselect RelTargetNativeQuery"
translateAggPredsSubselect
  remotePermFetcher
  subselectAlias
  relTableNameAlias
  tableRelExp
  ( AggregationPredicatesImplementation
      RelInfo {riTarget = RelTargetTable relTableName}
      rowPermissions
      predicate
    ) = do
    mFilter <- traverse (translateBoolExp remotePermFetcher) (aggPredFilter predicate)
    rowPermExp <- translateBoolExp remotePermFetcher rowPermissions
    let relTableNameIdentifier = S.tableAliasToIdentifier relTableNameAlias
    -- SELECT <aggregate_function> AS <aggregate_function_alias>
    extractorsExp <- lift $ translateAggPredExtractor relTableNameIdentifier relTableName remotePermFetcher predicate
    -- FROM <array_relationship_table> AS <array_relationship_table_alias>
    let fromExp = pure $ S.FISimple relTableName $ Just $ S.toTableAlias relTableNameAlias
        -- WHERE <relationship_table_key> AND <row_permissions> AND <mFilter>
        whereExp = sqlAnd $ [tableRelExp, rowPermExp] ++ maybeToList mFilter
    pure
      $ S.mkSelFromItem
        S.mkSelect
          { S.selExtr = [extractorsExp],
            S.selFrom = Just $ S.FromExp fromExp,
            S.selWhere = Just $ S.WhereFrag $ S.simplifyBoolExp whereExp
          }
        subselectAlias

translateAggPredExtractor ::
  forall pgKind m.
  (Backend ('Postgres pgKind), MonadIO m, MonadError QErr m) =>
  TableIdentifier ->
  TableName ('Postgres pgKind) ->
  RemotePermissionFetcher ->
  AggregationPredicate ('Postgres pgKind) S.SQLExp ->
  m S.Extractor
translateAggPredExtractor relTableNameIdentifier relTableName remotePermFetcher (AggregationPredicate {aggPredFunctionName, aggPredArguments}) = do
  predArgsExp <- toList <$> translateAggPredArguments aggPredArguments relTableNameIdentifier remotePermFetcher
  let aggAlias = S.toColumnAlias $ identifierWithSuffix relTableName aggPredFunctionName
  pure $ S.Extractor (S.SEFnApp aggPredFunctionName predArgsExp Nothing) (Just aggAlias)

translateAggPredArguments ::
  forall pgKind m.
  (Backend ('Postgres pgKind), MonadIO m, MonadError QErr m) =>
  AggregationPredicateArguments ('Postgres pgKind) S.SQLExp ->
  TableIdentifier ->
  RemotePermissionFetcher ->
  m (NonEmpty S.SQLExp)
translateAggPredArguments predArgs relTableNameIdentifier remotePermFetcher =
  case predArgs of
    AggregationPredicateArgumentsStar -> pure (pure $ S.SEStar Nothing)
    (AggregationPredicateArguments cols) -> do
      traverse
        ( \(column, redactionExp) ->
            withRedactionExp (S.QualifiedIdentifier relTableNameIdentifier Nothing) redactionExp remotePermFetcher
              $ S.mkQIdenExp relTableNameIdentifier column
        )
        cols

translateTableRelationship :: (Monad m) => RelMapping ('Postgres pgKind) -> TableIdentifier -> BoolExpM m S.BoolExp
translateTableRelationship colMapping relTableNameIdentifier = do
  BoolExpCtx {currTableReference} <- ask
  pure
    $ sqlAnd
    $ flip map (HashMap.toList $ unRelMapping colMapping)
    $ \(lCol, rCol) ->
      S.BECompare
        S.SEQ
        (S.mkIdentifierSQLExp (S.QualifiedIdentifier relTableNameIdentifier Nothing) rCol)
        (S.mkIdentifierSQLExp currTableReference lCol)

data LHSField b
  = LColumn FieldName
  | LComputedField QualifiedFunction (FunctionArgsExp b (SQLExpression b))

mkComputedFieldFunctionExp ::
  S.Qual ->
  QualifiedFunction ->
  FunctionArgsExp ('Postgres pgKind) (SQLExpression ('Postgres pgKind)) ->
  Maybe S.TableAlias ->
  S.FunctionExp
mkComputedFieldFunctionExp qual function functionArgs alias =
  -- "function_schema"."function_name"("qual".*)
  let tableRowInput = S.SEStar $ Just qual
      resolvedFunctionArgs =
        let FunctionArgsExp {..} = fmap (onArgumentExp tableRowInput (S.SEIdentifier . Identifier)) functionArgs
         in S.FunctionArgs _faePositional _faeNamed
   in S.FunctionExp function resolvedFunctionArgs $ flip S.FunctionAlias Nothing <$> alias

sqlAnd :: [S.BoolExp] -> S.BoolExp
sqlAnd = foldr (S.BEBin S.AndOp) (S.BELit True)

mkFieldCompExp ::
  forall pgKind m.
  (Backend ('Postgres pgKind), MonadIO m, MonadError QErr m) =>
  S.Qual ->
  S.Qual ->
  AnnRedactionExp ('Postgres pgKind) S.SQLExp ->
  LHSField ('Postgres pgKind) ->
  RemotePermissionFetcher ->
  OpExpG ('Postgres pgKind) S.SQLExp ->
  m S.BoolExp
mkFieldCompExp rootReference currTableReference lhsRedactionExp lhsField remotePermFetcher operationExpression = do
  sqlExp <- qLhsField
  pure $ mkCompExp sqlExp operationExpression
  where
    qLhsField = case lhsField of
      LColumn fieldName ->
        withRedactionExp currTableReference lhsRedactionExp remotePermFetcher
          -- "qual"."column" =
          $ S.SEQIdentifier
          $ S.QIdentifier currTableReference
          $ Identifier
          $ getFieldNameTxt fieldName
      LComputedField function sessionArgPresence ->
        withRedactionExp currTableReference lhsRedactionExp remotePermFetcher
          -- "function_schema"."function_name"("qual".*) =
          $ S.SEFunction
          $ mkComputedFieldFunctionExp currTableReference function sessionArgPresence Nothing

    mkQCol :: RootOrCurrentColumn ('Postgres pgKind) -> S.SQLExp
    mkQCol (RootOrCurrentColumn IsRoot col) = S.mkIdentifierSQLExp rootReference col
    mkQCol (RootOrCurrentColumn IsCurrent col) = S.mkIdentifierSQLExp currTableReference col

    mkCompExp :: SQLExpression ('Postgres pgKind) -> OpExpG ('Postgres pgKind) (SQLExpression ('Postgres pgKind)) -> S.BoolExp
    mkCompExp lhs = \case
      ACast casts -> mkCastsExp casts
      AEQ NullableComparison val -> equalsBoolExpBuilder lhs val
      AEQ NonNullableComparison val -> S.BECompare S.SEQ lhs val
      ANE NullableComparison val -> notEqualsBoolExpBuilder lhs val
      ANE NonNullableComparison val -> S.BECompare S.SNE lhs val
      AIN val -> S.BECompareAny S.SEQ lhs val
      ANIN val -> S.BENot $ S.BECompareAny S.SEQ lhs val
      AGT val -> S.BECompare S.SGT lhs val
      ALT val -> S.BECompare S.SLT lhs val
      AGTE val -> S.BECompare S.SGTE lhs val
      ALTE val -> S.BECompare S.SLTE lhs val
      ALIKE val -> S.BECompare S.SLIKE lhs val
      ANLIKE val -> S.BECompare S.SNLIKE lhs val
      CEQ rhsCol -> S.BECompare S.SEQ lhs $ mkQCol rhsCol
      CNE rhsCol -> S.BECompare S.SNE lhs $ mkQCol rhsCol
      CGT rhsCol -> S.BECompare S.SGT lhs $ mkQCol rhsCol
      CLT rhsCol -> S.BECompare S.SLT lhs $ mkQCol rhsCol
      CGTE rhsCol -> S.BECompare S.SGTE lhs $ mkQCol rhsCol
      CLTE rhsCol -> S.BECompare S.SLTE lhs $ mkQCol rhsCol
      ANISNULL -> S.BENull lhs
      ANISNOTNULL -> S.BENotNull lhs
      ABackendSpecific op -> case op of
        AILIKE val -> S.BECompare S.SILIKE lhs val
        ANILIKE val -> S.BECompare S.SNILIKE lhs val
        ASIMILAR val -> S.BECompare S.SSIMILAR lhs val
        ANSIMILAR val -> S.BECompare S.SNSIMILAR lhs val
        AREGEX val -> S.BECompare S.SREGEX lhs val
        AIREGEX val -> S.BECompare S.SIREGEX lhs val
        ANREGEX val -> S.BECompare S.SNREGEX lhs val
        ANIREGEX val -> S.BECompare S.SNIREGEX lhs val
        AContains val -> S.BECompare S.SContains lhs val
        AContainedIn val -> S.BECompare S.SContainedIn lhs val
        AHasKey val -> S.BECompare S.SHasKey lhs val
        AHasKeysAny val -> S.BECompare S.SHasKeysAny lhs val
        AHasKeysAll val -> S.BECompare S.SHasKeysAll lhs val
        AJsonbPathExists val -> S.BECompare S.SJsonbPathExists lhs (S.SETyAnn val (S.TypeAnn "jsonpath"))
        AJsonbPathMatch val -> S.BECompare S.SJsonbPathMatch lhs (S.SETyAnn val (S.TypeAnn "jsonpath"))
        AAncestor val -> S.BECompare S.SContains lhs val
        AAncestorAny val -> S.BECompare S.SContains lhs val
        ADescendant val -> S.BECompare S.SContainedIn lhs val
        ADescendantAny val -> S.BECompare S.SContainedIn lhs val
        AMatches val -> S.BECompare S.SREGEX lhs val
        AMatchesAny val -> S.BECompare S.SHasKey lhs val
        AMatchesFulltext val -> S.BECompare S.SMatchesFulltext lhs val
        ASTContains val -> mkGeomOpBe "ST_Contains" val
        ASTCrosses val -> mkGeomOpBe "ST_Crosses" val
        ASTEquals val -> mkGeomOpBe "ST_Equals" val
        ASTIntersects val -> mkGeomOpBe "ST_Intersects" val
        AST3DIntersects val -> mkGeomOpBe "ST_3DIntersects" val
        ASTOverlaps val -> mkGeomOpBe "ST_Overlaps" val
        ASTTouches val -> mkGeomOpBe "ST_Touches" val
        ASTWithin val -> mkGeomOpBe "ST_Within" val
        AST3DDWithinGeom (DWithinGeomOp r val) -> applySQLFn "ST_3DDWithin" [lhs, val, r]
        ASTDWithinGeom (DWithinGeomOp r val) -> applySQLFn "ST_DWithin" [lhs, val, r]
        ASTDWithinGeog (DWithinGeogOp r val sph) -> applySQLFn "ST_DWithin" [lhs, val, r, sph]
        ASTIntersectsRast val -> applySTIntersects [lhs, val]
        ASTIntersectsNbandGeom (STIntersectsNbandGeommin nband geommin) -> applySTIntersects [lhs, nband, geommin]
        ASTIntersectsGeomNband (STIntersectsGeomminNband geommin mNband) -> applySTIntersects [lhs, geommin, withSQLNull mNband]
      where
        mkGeomOpBe fn v = applySQLFn fn [lhs, v]

        applySQLFn f exps = S.BEExp $ S.SEFnApp f exps Nothing

        applySTIntersects = applySQLFn "ST_Intersects"

        withSQLNull = fromMaybe S.SENull

        mkCastsExp casts =
          sqlAnd . flip map (HashMap.toList casts) $ \(targetType, operations) ->
            let targetAnn = S.mkTypeAnn $ CollectableTypeScalar targetType
             in sqlAnd $ map (mkCompExp (S.SETyAnn lhs targetAnn)) operations

withRedactionExp ::
  (Backend ('Postgres pgKind), MonadIO m, MonadError QErr m) =>
  S.Qual ->
  AnnRedactionExp ('Postgres pgKind) S.SQLExp ->
  RemotePermissionFetcher ->
  S.SQLExp ->
  m S.SQLExp
withRedactionExp tableQual redactionExp remotePermFetcher sqlExpression =
  -- Check out [SQL generation for inherited role]
  case redactionExp of
    NoRedaction -> pure sqlExpression
    RedactIfFalse gBoolExp -> do
      boolExp <- S.simplifyBoolExp <$> toSQLBoolExp remotePermFetcher tableQual gBoolExp
      pure $ S.SECond boolExp sqlExpression S.SENull
