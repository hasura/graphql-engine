module Hasura.GraphQL.Logging.QueryLogSpec
  ( spec,
  )
where

import Data.Aeson qualified as J
import Data.HashMap.Strict qualified as HashMap
import Data.HashSet qualified as HashSet
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.UUID qualified as UUID
import Hasura.Authentication.Role (adminRoleName)
import Hasura.Base.Error (Code (..), QErr (..), QErrExtra (..), err500)
import Hasura.Eventing.EventTrigger (mkEventInternalErr)
import Hasura.GraphQL.Execute.Subscription.Options (mkSubscriptionsOptions)
import Hasura.GraphQL.Execute.Subscription.Poll.Common qualified as Poll
import Hasura.GraphQL.Logging.QueryLog
import Hasura.GraphQL.Namespace (RootFieldAlias (..))
import Hasura.GraphQL.ParameterizedQueryHash (mkUnsafeParameterizedQueryHash)
import Hasura.GraphQL.Transport.HTTP.Protocol qualified as Protocol
import Hasura.GraphQL.Transport.WebSocket qualified as WS
import Hasura.Logging qualified as Log
import Hasura.Prelude
import Hasura.RQL.Types.BackendType qualified as Backend
import Hasura.RQL.Types.Common (defaultSource)
import Hasura.RQL.Types.Subscription (SubscriptionType (LiveQuery, Streaming))
import Hasura.Server.Logging
import Hasura.Server.Types
import Language.GraphQL.Draft.Syntax qualified as G
import Network.Wai.Extended qualified as Wai
import Test.Hspec qualified as Hspec

spec :: Hspec.Spec
spec = Hspec.describe "QueryLog Masking" $ do
  maskQueryLogSpec
  maskPreparedArgumentsSpec
  maskPostgresErrorArgumentsSpec
  maskJsonValueSpec

mkName :: Text -> G.Name
mkName t = fromMaybe (error "invalid name") (G.mkName t)

mkVariableValues :: [(Text, J.Value)] -> Protocol.VariableValues
mkVariableValues = HashMap.fromList . map (first mkName)

mkTestQueryLog :: Protocol.VariableValues -> Maybe GeneratedQuery -> QueryLog
mkTestQueryLog vars mGenSql =
  QueryLog
    { _qlQuery =
        Protocol.GQLReq
          { Protocol._grOperationName = Nothing,
            Protocol._grQuery = Protocol.GQLQueryText "query { test }",
            Protocol._grVariables = Just vars
          },
      _qlGeneratedSql = fmap (\gq -> (RootFieldAlias Nothing (mkName "testField"), gq)) mGenSql,
      _qlRequestId = RequestId "test-request-id",
      _qlKind = QueryLogKindDatabase Nothing
    }

maskQueryLogSpec :: Hspec.Spec
maskQueryLogSpec =
  Hspec.describe "maskQueryLog" $ do
    Hspec.it "returns unchanged QueryLog when maskedKeys is empty" $ do
      let vars = mkVariableValues [("password", J.String "secret123"), ("name", J.String "Alice")]
          ql = mkTestQueryLog vars Nothing
          result = maskQueryLog HashSet.empty ql

      Protocol._grVariables (_qlQuery result)
        `Hspec.shouldBe` Just vars

    Hspec.it "masks matching variable values" $ do
      let vars = mkVariableValues [("password", J.String "secret123"), ("name", J.String "Alice")]
          ql = mkTestQueryLog vars Nothing
          maskedKeys = HashSet.fromList ["password"]
          result = maskQueryLog maskedKeys ql
          expected = mkVariableValues [("password", J.String "[MASKED]"), ("name", J.String "Alice")]

      Protocol._grVariables (_qlQuery result)
        `Hspec.shouldBe` Just expected

    Hspec.it "masks multiple variable keys" $ do
      let vars = mkVariableValues [("password", J.String "secret"), ("email", J.String "a@b.com"), ("name", J.String "Alice")]
          ql = mkTestQueryLog vars Nothing
          maskedKeys = HashSet.fromList ["password", "email"]
          result = maskQueryLog maskedKeys ql

      case Protocol._grVariables (_qlQuery result) of
        Nothing -> Hspec.expectationFailure "Expected generated SQL to be present"
        Just resultVars -> do
          HashMap.lookup (mkName "password") resultVars `Hspec.shouldBe` Just (J.String "[MASKED]")
          HashMap.lookup (mkName "email") resultVars `Hspec.shouldBe` Just (J.String "[MASKED]")
          HashMap.lookup (mkName "name") resultVars `Hspec.shouldBe` Just (J.String "Alice")

    Hspec.it "masks prepared_arguments in generated SQL" $ do
      let vars = mkVariableValues [("name", J.String "Alice")]
          genQuery =
            GeneratedQuery
              { _gqQueryString = "SELECT * FROM users WHERE password = $1",
                _gqPreparedArgs =
                  J.object
                    [ "password" J..= J.String "secret",
                      "name" J..= J.String "Alice"
                    ]
              }
          ql = mkTestQueryLog vars (Just genQuery)
          maskedKeys = HashSet.fromList ["password"]
          result = maskQueryLog maskedKeys ql

      case _qlGeneratedSql result of
        Just (_, gq) -> do
          let expected =
                J.object
                  [ "password" J..= J.String "[MASKED]",
                    "name" J..= J.String "Alice"
                  ]
          _gqPreparedArgs gq `Hspec.shouldBe` expected
        Nothing -> Hspec.expectationFailure "Expected generated SQL to be present"

    Hspec.it "handles Nothing variables gracefully" $ do
      let ql =
            QueryLog
              { _qlQuery =
                  Protocol.GQLReq
                    { Protocol._grOperationName = Nothing,
                      Protocol._grQuery = Protocol.GQLQueryText "query { test }",
                      Protocol._grVariables = Nothing
                    },
                _qlGeneratedSql = Nothing,
                _qlRequestId = RequestId "test-request-id",
                _qlKind = QueryLogKindDatabase Nothing
              }
          maskedKeys = HashSet.fromList ["password"]
          result = maskQueryLog maskedKeys ql

      Protocol._grVariables (_qlQuery result) `Hspec.shouldBe` Nothing

maskPreparedArgumentsSpec :: Hspec.Spec
maskPreparedArgumentsSpec =
  Hspec.describe "maskPreparedArguments" $ do
    Hspec.it "masks every positional argument value, keeping its position" $ do
      let genQuery =
            GeneratedQuery
              { _gqQueryString = "SELECT * FROM users WHERE email = (($2)::text) AND id = (($3)::integer)",
                _gqPreparedArgs = J.toJSON [[J.Number 1, J.object ["x-hasura-role" J..= J.String "example"]], [J.Number 2, J.String "alice@example.com"], [J.Number 3, J.Number 42]]
              }
          result = maskPreparedArguments (mkTestQueryLog (mkVariableValues []) (Just genQuery))

      fmap (_gqPreparedArgs . snd) (_qlGeneratedSql result)
        `Hspec.shouldBe` Just (J.toJSON [[J.Number 1, J.String "[MASKED]"], [J.Number 2, J.String "[MASKED]"], [J.Number 3, J.String "[MASKED]"]])

    Hspec.it "keeps the query text and the request variables" $ do
      let vars = mkVariableValues [("name", J.String "Alice")]
          genQuery = GeneratedQuery "SELECT 1" (J.toJSON [[J.Number 2, J.String "Alice"]])
          result = maskPreparedArguments (mkTestQueryLog vars (Just genQuery))

      fmap (_gqQueryString . snd) (_qlGeneratedSql result) `Hspec.shouldBe` Just "SELECT 1"
      Protocol._grVariables (_qlQuery result) `Hspec.shouldBe` Just vars

    Hspec.it "leaves backends without prepared arguments as they are" $ do
      let genQuery = GeneratedQuery "SELECT 1" J.Null
          result = maskPreparedArguments (mkTestQueryLog (mkVariableValues []) (Just genQuery))

      fmap (_gqPreparedArgs . snd) (_qlGeneratedSql result) `Hspec.shouldBe` Just J.Null

maskPostgresErrorArgumentsSpec :: Hspec.Spec
maskPostgresErrorArgumentsSpec = Hspec.describe "maskPostgresErrorArguments" $ do
  Hspec.it "masks SQL arguments in an HTTP error log without changing other details" $ do
    let loggedError =
          olError
            $ hlcOperation
            $ mkHttpErrorLogContext
              Nothing
              enabled
              (RequestId "test-id")
              Wai.defaultRequest
              (mempty, Nothing)
              original
              Nothing
              Nothing
              []
    fmap J.toJSON loggedError `Hspec.shouldBe` Just (J.toJSON (withArguments ["[MASKED]", "[MASKED]"]))

  Hspec.it "leaves Postgres errors unchanged when masking is disabled" $ do
    J.toJSON (maskPostgresErrorArguments disabled original) `Hspec.shouldBe` J.toJSON original

  Hspec.it "leaves unrelated internal errors and extensions unchanged" $ do
    let unrelated = original {qeInternal = Just $ ExtraInternal $ J.object ["arguments" J..= ["unrelated" :: Text]]}
        extensions = original {qeInternal = ExtraExtensions . J.toJSON <$> qeInternal original}
    J.toJSON (maskPostgresErrorArguments enabled unrelated) `Hspec.shouldBe` J.toJSON unrelated
    (qeInternal (maskPostgresErrorArguments enabled extensions) == qeInternal extensions) `Hspec.shouldBe` True

  Hspec.it "redacts WebSocket operation errors without changing other event types" $ do
    let logged settings = J.toJSON . WS.maskOperationErrorForLog settings
    logged enabled (WS.ODQueryErr original) `Hspec.shouldBe` J.toJSON (WS.ODQueryErr masked)
    logged disabled (WS.ODQueryErr original) `Hspec.shouldBe` J.toJSON (WS.ODQueryErr original)
    logged enabled WS.ODCompleted `Hspec.shouldBe` J.toJSON WS.ODCompleted

  for_ [LiveQuery, Streaming] $ \kind ->
    Hspec.it ("redacts " <> show kind <> " poller errors in the CE log hook") $ do
      let details = pollDetails kind original
      seen <- newIORef Nothing
      let logger :: Log.Logger Log.Hasura
          logger = Log.Logger $ \entry -> do
            let (_, _, value) = Log.toEngineLog @_ @Log.Hasura entry
            liftIO $ writeIORef seen (Just value)
          expected err = let (_, _, val) = Log.toEngineLog @Poll.PollDetails @Log.Hasura (pollDetails kind err) in Just val
      Poll.defaultSubscriptionPostPollHook logger LogMaskedPreparedArgumentsEnabled details
      readIORef seen `Hspec.shouldReturn` expected masked
      Poll.defaultSubscriptionPostPollHook logger LogMaskedPreparedArgumentsDisabled details
      readIORef seen `Hspec.shouldReturn` expected original

  Hspec.it "redacts database errors in event-trigger logs only when enabled" $ do
    let logged policy err =
          let (_, _, value) = Log.toEngineLog @_ @Log.Hasura (mkEventInternalErr policy err)
           in value
    logged LogMaskedPreparedArgumentsEnabled original `Hspec.shouldBe` J.toJSON masked
    logged LogMaskedPreparedArgumentsDisabled original `Hspec.shouldBe` J.toJSON original
  where
    masked = withArguments ["[MASKED]", "[MASKED]"]
    pollDetails kind err =
      Poll.PollDetails
        { Poll._pdPollerId = Poll.PollerId UUID.nil,
          Poll._pdKind = kind,
          Poll._pdBackend = Backend.Postgres Backend.Vanilla,
          Poll._pdGeneratedSql = "SELECT $1, $2",
          Poll._pdSnapshotTime = 0,
          Poll._pdBatches = [],
          Poll._pdTotalTime = 0,
          Poll._pdLiveQueryOptions = mkSubscriptionsOptions Nothing Nothing,
          Poll._pdSource = defaultSource,
          Poll._pdRole = adminRoleName,
          Poll._pdParameterizedQueryHash = mkUnsafeParameterizedQueryHash "hash",
          Poll._pdLogLevel = Log.LevelError,
          Poll._pdErrors = Just [Poll.PollDetailsError (Poll.BatchId 0) err]
        }
    original = withArguments ["session vars", "private value"]
    withArguments :: [Text] -> QErr
    withArguments arguments =
      (err500 PostgresError "test error")
        { qeInternal =
            Just
              $ ExtraInternal
              $ J.object
                [ "statement" J..= ("SELECT $1, $2" :: Text),
                  "arguments" J..= arguments,
                  "prepared" J..= True,
                  "error" J..= J.object ["status_code" J..= ("example" :: Text)]
                ]
        }
    enabled = disabled {_lsLogMaskedPreparedArguments = LogMaskedPreparedArgumentsEnabled}
    disabled =
      LoggingSettings
        { _lsEnabledLogTypes = mempty,
          _lsMetadataQueryLoggingMode = MetadataQueryLoggingDisabled,
          _lsHttpLogQueryOnlyOnError = HttpLogQueryOnlyOnErrorDisabled,
          _lsLogMaskedVariables = mempty,
          _lsLogMaskedPreparedArguments = LogMaskedPreparedArgumentsDisabled,
          _lsTriggersErrorLogLevelStatus = TriggersErrorLogLevelDisabled,
          _lsRedactEventTriggerLogs = RedactEventTriggerLogsDisabled,
          _lsRedactScheduledTriggerLogs = RedactScheduledTriggerLogsDisabled,
          _lsRedactActionHandlerLogs = RedactActionHandlerLogsDisabled
        }

maskJsonValueSpec :: Hspec.Spec
maskJsonValueSpec =
  Hspec.describe "maskJsonValue" $ do
    Hspec.it "masks nested object keys" $ do
      let input =
            J.object
              [ "user"
                  J..= J.object
                    [ "password" J..= J.String "secret",
                      "name" J..= J.String "Alice"
                    ]
              ]
          maskedKeys = HashSet.fromList ["password"]
          result = maskJsonValue maskedKeys input
          expected =
            J.object
              [ "user"
                  J..= J.object
                    [ "password" J..= J.String "[MASKED]",
                      "name" J..= J.String "Alice"
                    ]
              ]

      result `Hspec.shouldBe` expected

    Hspec.it "masks keys inside arrays" $ do
      let input =
            J.toJSON
              [ J.object ["password" J..= J.String "a"],
                J.object ["password" J..= J.String "b"]
              ]
          maskedKeys = HashSet.fromList ["password"]
          result = maskJsonValue maskedKeys input
          expected =
            J.toJSON
              [ J.object ["password" J..= J.String "[MASKED]"],
                J.object ["password" J..= J.String "[MASKED]"]
              ]

      result `Hspec.shouldBe` expected

    Hspec.it "leaves scalar values unchanged" $ do
      let input = J.String "hello"
          maskedKeys = HashSet.fromList ["password"]

      maskJsonValue maskedKeys input `Hspec.shouldBe` input

    Hspec.it "does nothing when maskedKeys is empty" $ do
      let input = J.object ["password" J..= J.String "secret"]

      maskJsonValue HashSet.empty input `Hspec.shouldBe` input
