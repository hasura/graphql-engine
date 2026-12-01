module Hasura.Server.LoggingSpec
  ( spec,
  )
where

import Control.Lens (toListOf)
import Data.Aeson qualified as J
import Data.Aeson.Lens (key, values)
import Data.Aeson.QQ.Simple (aesonQQ)
import Data.HashSet qualified as HashSet
import Hasura.Base.Error (Code (..), err400)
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
  where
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

    graphqlRequest = Wai.defaultRequest {Wai.rawPathInfo = "/v1/graphql"}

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
      _lsTriggersErrorLogLevelStatus = TriggersErrorLogLevelDisabled,
      _lsRedactEventTriggerLogs = RedactEventTriggerLogsDisabled,
      _lsRedactScheduledTriggerLogs = RedactScheduledTriggerLogsDisabled,
      _lsRedactActionHandlerLogs = RedactActionHandlerLogsDisabled
    }
