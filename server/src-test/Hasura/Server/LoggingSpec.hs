{-# LANGUAGE QuasiQuotes #-}

module Hasura.Server.LoggingSpec
  ( spec,
  )
where

import Control.Lens (toListOf)
import Data.Aeson qualified as J
import Data.Aeson.Lens (key, values)
import Data.Aeson.QQ.Simple (aesonQQ)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.HashSet qualified as HashSet
import Hasura.Base.Error (Code (..), QErr, err400, err401)
import Hasura.GraphQL.ParameterizedQueryHash (mkUnsafeParameterizedQueryHash)
import Hasura.GraphQL.Transport.HTTP.Protocol qualified as GH
import Hasura.Logging qualified as L
import Hasura.Prelude
import Hasura.Server.Logging
import Hasura.Server.Types
import Network.Wai.Extended qualified as Wai
import Test.Hspec qualified as Hspec

spec :: Hspec.Spec
spec = Hspec.describe "http-log variable masking" $ do
  Hspec.describe "mkHttpAccessLogContext" $ do
    Hspec.it "masks matching keys in the logged request" $ do
      olQuery (hlcOperation (accessLog maskedSettings singleRequest Nothing))
        `Hspec.shouldBe` Just maskedSingleRequest

    Hspec.it "leaves the logged request unchanged when no keys are configured" $ do
      olQuery (hlcOperation (accessLog (settings HashSet.empty) singleRequest Nothing))
        `Hspec.shouldBe` Just singleRequest

    Hspec.it "masks the operation name when only that field is logged" $ do
      let errorOnlySettings =
            (settings (HashSet.singleton "operationName"))
              { _lsHttpLogQueryOnlyOnError = HttpLogQueryOnlyOnErrorEnabled
              }
      olQuery (hlcOperation (accessLog errorOnlySettings [aesonQQ|{"operationName":"example"}|] Nothing))
        `Hspec.shouldBe` Just [aesonQQ|{"operationName":"[MASKED]"}|]

    Hspec.it "does not add the query string to the logged URL" $ do
      hlPath (hlcHttpInfo (accessLog maskedSettings singleRequest Nothing))
        `Hspec.shouldBe` "/v1/graphql"

    Hspec.it "masks matching keys in every operation of a batched request" $ do
      let batchedRequest = J.toJSON [singleRequest, singleRequest]
          maskedBatchedRequest = J.toJSON [maskedSingleRequest, maskedSingleRequest]
          opLogs =
            GH.GQLBatchedReqs
              [ GQLQueryOperationSuccess (GQLQueryOperationSuccessLog gqlReq 0 0 0 (mkUnsafeParameterizedQueryHash "hash")),
                GQLQueryOperationError (GQLQueryOperationErrorLog gqlReq (err400 ValidationFailed "failed"))
              ]
          batchQueries =
            toListOf (values . key "query")
              $ J.toJSON
              $ hlcBatchedOperations
              $ accessLog maskedSettings batchedRequest (Just opLogs)
      batchQueries `Hspec.shouldBe` replicate 2 maskedBatchedRequest

  Hspec.describe "mkHttpErrorLogContext" $ do
    Hspec.it "masks matching keys in the logged request" $ do
      let ctx =
            mkHttpErrorLogContext
              Nothing
              maskedSettings
              (RequestId "request-id")
              graphqlRequest
              (J.encode singleRequest, Just singleRequest)
              (err400 ValidationFailed "failed")
              Nothing
              Nothing
              []
      olQuery (hlcOperation ctx) `Hspec.shouldBe` Just maskedSingleRequest

    Hspec.it "masks a JSON REST payload that the handler did not parse for logging" $ do
      let payload = [aesonQQ|{"password":"example","page":2}|]
          op = errorOperation maskedSettings "/api/rest/example" (J.encode (payload :: J.Value)) (err400 ValidationFailed "failed")
      olQuery op `Hspec.shouldBe` Just [aesonQQ|{"password":"[MASKED]","page":2}|]
      olRawQuery op `Hspec.shouldBe` Nothing

    Hspec.it "masks an unparsed JSON body on authentication failure" $ do
      let op = errorOperation maskedSettings "/v1/graphql/explain" (J.encode singleRequest) (err401 AccessDenied "denied")
      olQuery op `Hspec.shouldBe` Just maskedSingleRequest
      olRawQuery op `Hspec.shouldBe` Nothing

    Hspec.it "omits invalid JSON when masking is enabled" $ do
      let op = errorOperation maskedSettings "/api/rest/example" "not JSON" (err400 ValidationFailed "failed")
      olQuery op `Hspec.shouldBe` Nothing
      olRawQuery op `Hspec.shouldBe` Nothing

    Hspec.it "preserves legacy raw logging with no configured names" $ do
      let op = errorOperation (settings HashSet.empty) "/v1/graphql" "not JSON" (err400 ValidationFailed "failed")
      olQuery op `Hspec.shouldBe` Nothing
      olRawQuery op `Hspec.shouldBe` Just "not JSON"

    Hspec.it "does not log unparsed bodies when payload logging is disabled for metadata" $ do
      let op = errorOperation maskedSettings "/v1/metadata" (J.encode singleRequest) (err401 AccessDenied "denied")
      olQuery op `Hspec.shouldBe` Just [aesonQQ|{"type":null}|]
      olRawQuery op `Hspec.shouldBe` Nothing
  where
    errorOperation :: LoggingSettings -> ByteString -> BL.ByteString -> QErr -> OperationLog
    errorOperation loggingSettings path body err =
      hlcOperation
        $ mkHttpErrorLogContext
          Nothing
          loggingSettings
          (RequestId "request-id")
          (Wai.defaultRequest {Wai.rawPathInfo = path})
          (body, Nothing)
          err
          Nothing
          Nothing
          []

    accessLog loggingSettings parsedReq =
      mkHttpAccessLogContext
        Nothing
        loggingSettings
        (RequestId "request-id")
        graphqlRequest
        (J.encode parsedReq, Just parsedReq)
        0
        mempty
        Nothing
        Nothing
        []
        RequestModeSingle

    graphqlRequest = Wai.defaultRequest {Wai.rawPathInfo = "/v1/graphql", Wai.rawQueryString = "?page=2"}

    maskedSettings = settings (HashSet.fromList ["password", "apiKey"])

    gqlReq =
      GH.GQLReq
        { GH._grOperationName = Nothing,
          GH._grQuery = GH.GQLQueryText "mutation",
          GH._grVariables = Nothing
        }

singleRequest :: J.Value
singleRequest =
  [aesonQQ|
    { "query": "mutation ($password: String!, $obj: input!) { f }",
      "variables": {
        "password": "secret",
        "name": "Alice",
        "obj": {"apiKey": "nested-secret", "id": 1}
      }
    }
  |]

maskedSingleRequest :: J.Value
maskedSingleRequest =
  [aesonQQ|
    { "query": "mutation ($password: String!, $obj: input!) { f }",
      "variables": {
        "password": "[MASKED]",
        "name": "Alice",
        "obj": {"apiKey": "[MASKED]", "id": 1}
      }
    }
  |]

-- | Logging settings with query-log enabled, which is what makes http-log
-- include the request payload.
settings :: HashSet Text -> LoggingSettings
settings maskedKeys =
  LoggingSettings
    { _lsEnabledLogTypes = HashSet.fromList [L.ELTHttpLog, L.ELTQueryLog],
      _lsMetadataQueryLoggingMode = MetadataQueryLoggingDisabled,
      _lsHttpLogQueryOnlyOnError = HttpLogQueryOnlyOnErrorDisabled,
      _lsLogMaskedVariables = maskedKeys,
      _lsLogMaskedPreparedArguments = LogMaskedPreparedArgumentsDisabled,
      _lsTriggersErrorLogLevelStatus = TriggersErrorLogLevelDisabled,
      _lsRedactEventTriggerLogs = RedactEventTriggerLogsDisabled,
      _lsRedactScheduledTriggerLogs = RedactScheduledTriggerLogsDisabled,
      _lsRedactActionHandlerLogs = RedactActionHandlerLogsDisabled
    }
