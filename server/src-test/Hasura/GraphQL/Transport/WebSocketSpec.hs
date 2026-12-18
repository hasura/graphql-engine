module Hasura.GraphQL.Transport.WebSocketSpec (spec) where

import Control.Concurrent.STM qualified as STM
import Hasura.GraphQL.Transport.WebSocket (beginOperation, claimOperation, finishOperation)
import Hasura.GraphQL.Transport.WebSocket.Protocol (unsafeMkOperationId)
import Hasura.Prelude
import StmContainers.Map qualified as STMMap
import Test.Hspec

spec :: Spec
spec =
  describe "operation registration"
    $ it "does not install a subscriber after its pending entry is claimed"
    $ do
      operationMap <- STM.atomically STMMap.new
      let operationId = unsafeMkOperationId "operation"
          subscriber = error "subscriber is not evaluated"
      operationLiveness <- beginOperation operationMap operationId Nothing
      STM.readTVarIO operationLiveness `shouldReturn` True
      claimed <- claimOperation operationMap operationId
      isJust claimed `shouldBe` True
      STM.readTVarIO operationLiveness `shouldReturn` False
      finishOperation operationMap operationId Nothing operationLiveness subscriber `shouldReturn` False
      fmap isNothing (STM.atomically $ STMMap.lookup operationId operationMap) `shouldReturn` True
