{-# LANGUAGE TemplateHaskell #-}

-- | Postgres Execute subscription
--
-- Multiplex is an optimization which allows us to group similar queries into a
-- single query, and routing the response rows afterwards. See
-- https://hasura.io/docs/latest/graphql/core/databases/postgres/subscriptions/execution-and-performance.html
-- for more details
--
-- See 'Hasura.Backends.Postgres.Instances.Execute'.
module Hasura.Backends.Postgres.Execute.Subscription
  ( MultiplexedQuery (..),
    QueryParametersInfo (..),
    mkMultiplexedQuery,
    mkStreamingMultiplexedQuery,
    resolveMultiplexedValue,
    validateVariablesTx,
    executeMultiplexedQuery,
    executeStreamingMultiplexedQuery,
    executeQuery,
    SubscriptionType (..),
  )
where

import Control.Lens
import Control.Monad.Writer
import Data.ByteString qualified as B
import Data.HashMap.Strict qualified as HashMap
import Data.HashMap.Strict.InsOrd qualified as InsOrdHashMap
import Data.HashSet qualified as Set
import Data.Semigroup.Generic
import Data.Text.Extended
import Database.PG.Query qualified as PG
import Hasura.Authentication.Session (SessionVariable, SessionVariables, fromSessionVariable, getSessionVariableValue, getSessionVariablesSet)
import Hasura.Backends.Postgres.Connection
import Hasura.Backends.Postgres.SQL.DML qualified as S
import Hasura.Backends.Postgres.SQL.Error
import Hasura.Backends.Postgres.SQL.Types
import Hasura.Backends.Postgres.SQL.Value
import Hasura.Backends.Postgres.Translate.BoolExp (rejectRemotePermissionFetch)
import Hasura.Backends.Postgres.Translate.Column (toTxtValue)
import Hasura.Backends.Postgres.Translate.Select qualified as DS
import Hasura.Backends.Postgres.Translate.Select.Internal.Helpers (customSQLToInnerCTEs, toQuery)
import Hasura.Backends.Postgres.Translate.Types (CustomSQLCTEs (..))
import Hasura.Backends.Postgres.Types.Column
import Hasura.Base.Error
import Hasura.GraphQL.Execute.Subscription.Plan
import Hasura.GraphQL.Parser.Names
import Hasura.Prelude hiding (runWriterT)
import Hasura.RQL.IR
import Hasura.RQL.Types.Backend
import Hasura.RQL.Types.BackendType
import Hasura.RQL.Types.Column
import Hasura.RQL.Types.Common
import Hasura.RQL.Types.Schema.Options (RemoveEmptySubscriptionResponses (..))
import Hasura.RQL.Types.Subscription
import Hasura.SQL.Types
import Language.GraphQL.Draft.Syntax qualified as G

----------------------------------------------------------------------------------------------------
-- Variables

subsAlias :: S.TableAlias
subsAlias = S.mkTableAlias "_subs"

subsIdentifier :: TableIdentifier
subsIdentifier = S.tableAliasToIdentifier subsAlias

resultIdAlias, resultVarsAlias :: S.ColumnAlias
resultIdAlias = S.mkColumnAlias "result_id"
resultVarsAlias = S.mkColumnAlias "result_vars"

fldRespAlias :: S.TableAlias
fldRespAlias = S.mkTableAlias "_fld_resp"

fldRespIdentifier :: TableIdentifier
fldRespIdentifier = S.tableAliasToIdentifier fldRespAlias

-- | Internal: Used to collect information about various parameters
-- of a subscription field's AST as we resolve them to SQL expressions.
data QueryParametersInfo (b :: BackendType) = QueryParametersInfo
  { _qpiReusableVariableValues :: HashMap G.Name (ColumnValue b),
    _qpiSyntheticVariableValues :: Seq (ColumnValue b),
    -- | The session variables that are referenced in the query root fld's AST.
    -- This information is used to determine a cohort's required session
    -- variables
    _qpiReferencedSessionVariables :: Set.HashSet SessionVariable
  }
  deriving (Generic)
  deriving (Semigroup, Monoid) via (GenericSemigroupMonoid (QueryParametersInfo b))

makeLenses ''QueryParametersInfo

-- | Checks if the provided arguments are valid values for their corresponding types.
-- | Generates SQL of the format "select 'v1'::t1, 'v2'::t2 ..."
validateVariablesTx ::
  forall pgKind f m.
  (Traversable f, MonadTx m, MonadIO m) =>
  f (ColumnValue ('Postgres pgKind)) ->
  m (ValidatedVariables f)
validateVariablesTx variableValues = do
  -- no need to test the types when there are no variables to test.
  unless (null variableValues) do
    let valSel = mkValidationSel $ toList variableValues
    PG.Discard () <- liftTx $ PG.rawQE dataExnErrHandler (PG.fromBuilder $ toSQL valSel) [] False
    pure ()
  pure . ValidatedVariables $ fmap (txtEncodedVal . cvValue) variableValues
  where
    mkExtr = flip S.Extractor Nothing . toTxtValue
    mkValidationSel vars =
      S.mkSelect {S.selExtr = map mkExtr vars}
    -- Explicitly look for the class of errors raised when the format of a value
    -- provided for a type is incorrect.
    dataExnErrHandler = mkTxErrorHandler (has _PGDataException)

----------------------------------------------------------------------------------------------------
-- Multiplexed queries

newtype MultiplexedQuery = MultiplexedQuery {unMultiplexedQuery :: PG.Query}
  deriving (Eq, Hashable, Show)

instance ToTxt MultiplexedQuery where
  toTxt = PG.getQueryText . unMultiplexedQuery

-- | Translate one root field of a subscription into the SQL @FROM@ item that the
-- multiplexed query selects from.
--
-- Remote relationship permission predicates are rejected; see Note [Remote
-- relationship permissions in subscriptions].
toSQLFromItem ::
  ( Backend ('Postgres pgKind),
    DS.PostgresTranslateSelect pgKind,
    MonadWriter CustomSQLCTEs m,
    MonadIO m,
    MonadError QErr m
  ) =>
  S.TableAlias ->
  QueryDB ('Postgres pgKind) Void S.SQLExp ->
  m S.FromItem
toSQLFromItem tableAlias = \case
  QDBSingleRow s -> S.mkSelFromItem <$> DS.mkSQLSelect fetcher JASSingleObject s <*> pure tableAlias
  QDBMultipleRows s -> S.mkSelFromItem <$> DS.mkSQLSelect fetcher JASMultipleRows s <*> pure tableAlias
  QDBAggregation s -> S.mkSelFromItem <$> DS.mkAggregateSelect fetcher s <*> pure tableAlias
  QDBConnection s -> S.mkSelectWithFromItem <$> DS.mkConnectionSelect fetcher s <*> pure tableAlias
  QDBStreamMultipleRows s -> S.mkSelFromItem <$> DS.mkStreamSQLSelect fetcher s <*> pure tableAlias
  where
    -- See Note [Remote relationship permissions in subscriptions]
    fetcher = rejectRemotePermissionFetch

{- Note [Remote relationship permissions in subscriptions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A select permission may filter rows using a relationship to a table in
a *different* source (an 'AVRemoteRelationship' predicate), e.g. on @track@:

    { "albums": { "owner_id": { "_eq": "X-Hasura-User-Id" } } }

where @albums@ is a remote relationship to a table in another database. Postgres
can't join across sources, so 'translateBoolExp' resolves such a predicate
while *generating* the SQL: it queries the remote source (via 'getColVals') for the
matching join keys and bakes them into the generated SQL as a literal list:

    album_id IN ('1', '7', '12')

For queries and mutations that's fine, since SQL is generated afresh for every
request. A subscription, however, generates its SQL once, when the subscription
starts, and then re-runs that same SQL on every poll (shared by every
subscriber in the multiplexed cohort) for as long as the subscription is open.
The baked-in values are never refreshed, so the permission check is effectively
frozen at subscription start: if the user's access is revoked in the remote
source, an open subscription continues to deliver rows (including rows
inserted after the revocation) that a fresh request would deny. This is an
authorization bypass, not merely a staleness problem.

Supporting this properly would require re-fetching the remote values on every
poll (and splitting cohorts accordingly). Instead, such subscriptions are
rejected, as documented under "Limitations with remote relationship predicates"
in:
https://hasura.io/docs/2.0/auth/authorization/permissions/row-level-permissions/#limitations-with-remote-relationship-predicates

Where the predicate lives doesn't matter: it might be on the root table, on a
table reached through an object/array relationship or a table-returning
computed field, in a relationship or computed field used in @where@ or
@order_by@, in an inherited-role column redaction expression, and so on. Any
of these leads to values being baked in.

How we reject them
------------------
Previously this was enforced by a hand-written traversal of the subscription IR
looking for 'AVRemoteRelationship'. That traversal had to mirror everywhere the
SQL generator might translate a permission filter, and it fell out of sync (for
instance, it skipped table-returning computed fields entirely, which allowed
exactly the leak described above).

Instead, SQL generation can only resolve a remote relationship predicate through
the 'RemotePermissionFetcher' that its caller passes in (in place of the
'UserInfo' it would otherwise need for the remote query's session variables).
Queries and mutations pass 'remotePermissionFetcherFor' the user; subscriptions
pass 'rejectRemotePermissionFetch', which throws a @not-supported@ error.
Whatever the SQL generator visits is therefore exactly what gets checked, and
new IR constructors or new places where permissions are translated are covered
automatically. Note that subscription SQL generation doesn't take a 'UserInfo'
at all: please keep it that way, rather than giving it a way to fetch remote
values.
-}

-- | Alter streaming subscription or livequery SQL so that rows with empty
-- results (no new data) are filtered. This saves significant IO between
-- postgres and hasura for users with many multiplexed subscriptions which most
-- of the time return no new results. There is no observable change to the
-- graphql subscription client.
--
-- The main body of a subscription query, without this wrapper, returns
-- something like (e.g. for the streaming variant, 'mkStreamingMultiplexedQuery'):
--
--                 result_id               |                 result                 |       cursor
--   --------------------------------------+----------------------------------------+---------------------
--    4bd57826-7ed1-4aa0-869e-0bdc87bdd049 | {"Album_stream" : [{"Title":"ZZ1 3"}]} | {"Title" : "ZZ1 3"}
--    14cff8be-8fb7-425a-88c5-bd77428db955 | {"Album_stream" : []}                  | {"Title" : null}
--
-- ...or for live queries (and in this case):
--
--                 result_id               |                   result
--   --------------------------------------+--------------------------------------------
--    baa89ba1-7ad6-499d-a802-6fdcbc152ede | {"Artist_by_pk" : {"Name":"Billy Cobham"}}
--    14cff8be-8fb7-425a-88c5-bd77428db955 | {"Artist_by_pk" : null}
--
--
-- The `where` clause defined here strips rows like the second where there are
-- no new results.
--
-- This needs to stay compatible with both 'mkStreamingMultiplexedQuery' and
-- 'mkMultiplexedQuery'.
--
-- NOTE!: as far as I can tell this results in no change from the point of view
-- of a streaming subscriber client (they never receive empty results), and so
-- this behavior can likely be made the default for those (with thorough
-- review). However the behavior is strange for regular subscriptions; the
-- subscriber never receives empty results and so can't e.g. determine when the
-- query goes from some result to an empty result.
removeEmptyMultiplexedResults :: S.Select -> S.Select
removeEmptyMultiplexedResults inner =
  let -- is "value" neither an array nor a json null?:
      valueIsNonNullNonArray =
        S.BEBin
          S.AndOp
          ( S.BECompare
              S.SNE
              (S.SEFnApp "json_typeof" [S.SEIdentifier (Identifier "value")] Nothing)
              (S.SELit "array")
          )
          ( S.BECompare
              S.SNE
              (S.SEFnApp "json_typeof" [S.SEIdentifier (Identifier "value")] Nothing)
              (S.SELit "null")
          )
      -- ...or is it a non-empty array
      valueIsNonEmptyArray = S.BEBin S.AndOp jsonTypeOfValueIsArray arrayLengthIsGTZero
      jsonTypeOfValueIsArray =
        S.BECompare
          S.SEQ
          (S.SEFnApp "json_typeof" [S.SEIdentifier (Identifier "value")] Nothing)
          (S.SELit "array")
      arrayLengthIsGTZero =
        S.BECompare
          S.SGT
          (S.SEFnApp "json_array_length" [S.SEIdentifier (Identifier "value")] Nothing)
          (S.SELit "0")

      nonEmptyRowFilter :: S.WhereFrag
      nonEmptyRowFilter =
        S.WhereFrag
          $ S.BEExists
          $ S.mkSelect
            { S.selFrom =
                Just
                  $ S.FromExp
                    [ S.FIUnqualifiedFunc
                        ( S.UnqualifiedFunctionExp
                            (FunctionName "json_each")
                            (S.FunctionArgs [S.SEIdentifier $ Identifier "result"] mempty)
                            Nothing
                        )
                    ],
              S.selExtr = S.dummySelectList,
              S.selWhere =
                Just
                  $ S.WhereFrag
                  -- we need to be careful to support 'null', '[]' and '{..}' here
                  $ S.BEBin S.OrOp valueIsNonEmptyArray valueIsNonNullNonArray
            }
   in -- Ultimately, we select all the multiplexed results, and filter according to
      -- the definition above.
      S.mkSelect
        { S.selFrom = Just $ S.FromExp [S.FISelect (S.Lateral False) inner "_multiplex"],
          S.selExtr = [S.Extractor (S.SEStar Nothing) Nothing],
          S.selWhere = Just nonEmptyRowFilter
        }

mkMultiplexedQuery ::
  ( Backend ('Postgres pgKind),
    DS.PostgresTranslateSelect pgKind,
    MonadIO m,
    MonadError QErr m
  ) =>
  RemoveEmptySubscriptionResponses ->
  InsOrdHashMap.InsOrdHashMap G.Name (QueryDB ('Postgres pgKind) Void S.SQLExp) ->
  m MultiplexedQuery
mkMultiplexedQuery removeEmptySubscriptionResponses rootFields = do
  (sqlFrom, customSQLCTEs) <-
    runWriterT
      $ traverse
        ( \(fieldAlias, resolvedAST) ->
            toSQLFromItem (S.mkTableAlias $ G.unName fieldAlias) resolvedAST
        )
        (InsOrdHashMap.toList rootFields)
  -- multiplexed queries may only contain read only raw queries
  let selectWith = case removeEmptySubscriptionResponses of
        RemoveEmptyResponses -> S.SelectWith [] (removeEmptyMultiplexedResults select)
        PreserveEmptyResponses -> S.SelectWith [] select

      select =
        S.mkSelect
          { S.selExtr =
              -- SELECT _subs.result_id, _fld_resp.root AS result
              [ S.Extractor (mkQualifiedIdentifier subsIdentifier (Identifier "result_id")) Nothing,
                S.Extractor (mkQualifiedIdentifier fldRespIdentifier (Identifier "root")) (Just $ S.toColumnAlias $ Identifier "result")
              ],
            S.selFrom =
              Just
                $ S.FromExp
                  [ S.FIJoin
                      $ S.JoinExpr subsInputFromItem S.LeftOuter responseLateralFromItem (S.JoinOn $ S.BELit True)
                  ]
          }
      -- LEFT OUTER JOIN LATERAL ( ... ) _fld_resp
      responseLateralFromItem = S.mkLateralFromItem selectRootFields fldRespAlias
      selectRootFields =
        S.mkSelect
          { S.selExtr = [S.Extractor rootFieldsJsonAggregate (Just $ S.toColumnAlias $ Identifier "root")],
            S.selCTEs = customSQLToInnerCTEs customSQLCTEs,
            S.selFrom =
              Just $ S.FromExp sqlFrom
          }
  pure $ MultiplexedQuery . toQuery $ selectWith
  where
    -- FROM unnest($1::uuid[], $2::json[]) _subs (result_id, result_vars)
    subsInputFromItem =
      S.FIUnnest
        [S.SEPrep 1 `S.SETyAnn` S.TypeAnn "uuid[]", S.SEPrep 2 `S.SETyAnn` S.TypeAnn "json[]"]
        subsAlias
        [S.toColumnAlias $ Identifier "result_id", S.toColumnAlias $ Identifier "result_vars"]

    -- json_build_object('field1', field1.root, 'field2', field2.root, ...)
    rootFieldsJsonAggregate = S.SEFnApp "json_build_object" rootFieldsJsonPairs Nothing
    rootFieldsJsonPairs = flip concatMap (InsOrdHashMap.keys rootFields) $ \fieldAlias ->
      [ S.SELit (G.unName fieldAlias),
        mkQualifiedIdentifier (aliasToIdentifier fieldAlias) (Identifier "root")
      ]

    mkQualifiedIdentifier prefix = S.SEQIdentifier . S.QIdentifier (S.QualifiedIdentifier prefix Nothing)
    aliasToIdentifier = TableIdentifier . G.unName

mkStreamingMultiplexedQuery ::
  ( Backend ('Postgres pgKind),
    DS.PostgresTranslateSelect pgKind,
    MonadIO m,
    MonadError QErr m
  ) =>
  RemoveEmptySubscriptionResponses ->
  (G.Name, (QueryDB ('Postgres pgKind) Void S.SQLExp)) ->
  m MultiplexedQuery
mkStreamingMultiplexedQuery removeEmptySubscriptionResponses (fieldAlias, resolvedAST) = do
  (fromSQL, customSQLCTEs) <- runWriterT (toSQLFromItem (S.mkTableAlias $ G.unName fieldAlias) resolvedAST)
  let selectWith = case removeEmptySubscriptionResponses of
        RemoveEmptyResponses -> S.SelectWith [] (removeEmptyMultiplexedResults select)
        PreserveEmptyResponses -> S.SelectWith [] select
      select =
        S.mkSelect
          { S.selExtr =
              -- SELECT _subs.result_id, _fld_resp.root, _fld_resp.cursor AS result
              [ S.Extractor (mkQualifiedIdentifier subsIdentifier (Identifier "result_id")) Nothing,
                S.Extractor (mkQualifiedIdentifier fldRespIdentifier (Identifier "root")) (Just $ S.toColumnAlias $ Identifier "result"),
                S.Extractor (mkQualifiedIdentifier fldRespIdentifier (Identifier "cursor")) (Just $ S.toColumnAlias $ Identifier "cursor")
              ],
            S.selFrom =
              Just
                $ S.FromExp
                  [ S.FIJoin
                      $ S.JoinExpr subsInputFromItem S.LeftOuter responseLateralFromItem (S.JoinOn $ S.BELit True)
                  ]
          }
      -- LEFT OUTER JOIN LATERAL ( ... ) _fld_resp
      responseLateralFromItem = S.mkLateralFromItem selectRootFields fldRespAlias

      selectRootFields =
        S.mkSelect
          { S.selExtr = [(S.Extractor rootFieldJsonAggregate (Just $ S.toColumnAlias $ Identifier "root")), cursorExtractor],
            S.selCTEs = customSQLToInnerCTEs customSQLCTEs,
            S.selFrom =
              Just $ S.FromExp [fromSQL]
          }
  pure $ MultiplexedQuery . toQuery $ selectWith
  where
    -- FROM unnest($1::uuid[], $2::json[]) _subs (result_id, result_vars)
    subsInputFromItem =
      S.FIUnnest
        [S.SEPrep 1 `S.SETyAnn` S.TypeAnn "uuid[]", S.SEPrep 2 `S.SETyAnn` S.TypeAnn "json[]"]
        subsAlias
        [resultIdAlias, resultVarsAlias]

    -- json_build_object('field1', field1.root, 'field2', field2.root, ...)
    rootFieldJsonAggregate = S.SEFnApp "json_build_object" rootFieldJsonPair Nothing
    rootFieldJsonPair =
      [ S.SELit (G.unName fieldAlias),
        mkQualifiedIdentifier (aliasToIdentifier fieldAlias) (Identifier "root")
      ]

    -- to_json("root"."cursor") AS "cursor"
    cursorSQLExp = S.SEFnApp "to_json" [mkQualifiedIdentifier (aliasToIdentifier fieldAlias) (Identifier "cursor")] Nothing
    cursorExtractor = S.Extractor cursorSQLExp (Just $ S.toColumnAlias $ Identifier "cursor")
    mkQualifiedIdentifier prefix = S.SEQIdentifier . S.QIdentifier (S.QualifiedIdentifier prefix Nothing)
    aliasToIdentifier = TableIdentifier . G.unName

-- | Resolves an 'GR.UnresolvedVal' by converting 'GR.UVPG' values to SQL
-- expressions that refer to the @result_vars@ input object, collecting information
-- about various parameters of the query along the way.
resolveMultiplexedValue ::
  ( MonadState (QueryParametersInfo ('Postgres pgKind)) m,
    MonadError QErr m
  ) =>
  SessionVariables ->
  UnpreparedValue ('Postgres pgKind) ->
  m S.SQLExp
resolveMultiplexedValue allSessionVars = \case
  UVParameter provenance colVal -> do
    varJsonPath <- case provenance of
      FromGraphQL varInfo -> do
        let varName = getName varInfo
        modifying qpiReusableVariableValues $ HashMap.insert varName colVal
        pure ["query", G.unName varName]
      _ -> do
        syntheticVarIndex <- use (qpiSyntheticVariableValues . to length)
        modifying qpiSyntheticVariableValues (|> colVal)
        pure ["synthetic", tshow syntheticVarIndex]
    pure $ fromResVars (CollectableTypeScalar $ unsafePGColumnToBackend $ cvType colVal) varJsonPath
  UVSessionVar ty sessVar -> do
    _ <-
      getSessionVariableValue sessVar allSessionVars
        `onNothing` throw400
          NotFound
          ("missing session variable: " <>> sessVar)
    modifying qpiReferencedSessionVariables (Set.insert sessVar)
    pure $ fromResVars ty ["session", fromSessionVariable sessVar]
  UVLiteral sqlExp -> pure sqlExp
  UVSession -> do
    -- if the entire session is referenced, then add all session vars in referenced vars
    modifying qpiReferencedSessionVariables (const $ getSessionVariablesSet allSessionVars)
    pure $ fromResVars (CollectableTypeScalar PGJSON) ["session"]
  where
    fromResVars pgType jPath =
      addTypeAnnotation pgType
        $ S.SEOpApp
          (S.SQLOp "#>>")
          [ S.SEQIdentifier $ S.QIdentifier (S.QualifiedIdentifier subsIdentifier Nothing) (Identifier "result_vars"),
            S.SEArray $ map S.SELit jPath
          ]
    addTypeAnnotation pgType =
      flip S.SETyAnn (S.mkTypeAnn pgType) . case pgType of
        CollectableTypeScalar scalarType -> withConstructorFn scalarType
        CollectableTypeArray _ -> id

----------------------------------------------------------------------------------------------------
-- Execution

executeMultiplexedQuery ::
  (MonadTx m) =>
  MultiplexedQuery ->
  [(CohortId, CohortVariables)] ->
  m [(CohortId, B.ByteString)]
executeMultiplexedQuery (MultiplexedQuery query) cohorts =
  executeQuery query cohorts

executeStreamingMultiplexedQuery ::
  (MonadTx m) =>
  MultiplexedQuery ->
  [(CohortId, CohortVariables)] ->
  m [(CohortId, B.ByteString, PG.ViaJSON CursorVariableValues)]
executeStreamingMultiplexedQuery (MultiplexedQuery query) cohorts = do
  executeQuery query cohorts

-- | Internal; used by both 'executeMultiplexedQuery', 'executeStreamingMultiplexedQuery'
-- and 'pgDBSubscriptionExplain'.
executeQuery ::
  (MonadTx m, PG.FromRes a) =>
  PG.Query ->
  [(CohortId, CohortVariables)] ->
  m a
executeQuery query cohorts =
  let (cohortIds, cohortVars) = unzip cohorts
      preparedArgs = (CohortIdArray cohortIds, CohortVariablesArray cohortVars)
   in liftTx $ PG.withQE defaultTxErrorHandler query preparedArgs True
