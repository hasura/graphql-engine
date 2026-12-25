{-# LANGUAGE NumericUnderscores #-}

module Hasura.GraphQL.Transport.SSESpec (spec) where

import Control.Concurrent.Async qualified as A
import Control.Concurrent.Extended (sleep)
import Control.Concurrent.STM qualified as STM
import Control.Exception (AsyncException (ThreadKilled), IOException, throwIO, try)
import Data.Aeson.Encoding qualified as J
import Data.IORef
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Hasura.GraphQL.Transport.HTTP.Protocol (GQExecError (..))
import Hasura.GraphQL.Transport.SSE
import Hasura.GraphQL.Transport.WebSocket.Protocol
import Hasura.GraphQL.Transport.WebSocket.Server qualified as WS
import Hasura.Prelude
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = do
  describe "streamPreference" $ do
    let accept values = streamPreference [("Accept", value) | value <- values]
    it "never streams unless asked to" $ do
      accept [] `shouldBe` StreamNever
      accept ["*/*"] `shouldBe` StreamNever
      accept ["application/json"] `shouldBe` StreamNever
      accept ["text/event-stream;q=0"] `shouldBe` StreamNever
      accept ["text/event-stream; q=0.000, application/json"] `shouldBe` StreamNever
    it "always streams if JSON is not acceptable" $ do
      accept ["text/event-stream"] `shouldBe` StreamAlways
      accept ["Text/Event-Stream; charset=utf-8"] `shouldBe` StreamAlways
      accept ["text/event-stream, application/json;q=0"] `shouldBe` StreamAlways
      -- urql, for subscriptions
      accept ["text/event-stream, multipart/mixed"] `shouldBe` StreamAlways
    it "only streams subscriptions if JSON is acceptable as well" $ do
      -- urql, for queries and mutations
      accept ["application/graphql-response+json, application/graphql+json, application/json, text/event-stream, multipart/mixed"]
        `shouldBe` StreamSubscriptions
      accept ["text/event-stream, */*;q=0.1"] `shouldBe` StreamSubscriptions
      accept ["text/event-stream", "application/json"] `shouldBe` StreamSubscriptions

  describe "encodeSSE" $ do
    let opId = unsafeMkOperationId "1"
    it "encodes results" $ do
      encodeSSE (SMNext $ DataMsg opId $ Right "{\"a\":1}")
        `shouldBe` "event: next\ndata: {\"data\":{\"a\":1}}\n\n"
    it "puts results with line breaks on a single line" $ do
      encodeSSE (SMNext $ DataMsg opId $ Right "[1,\n2,\r\n3,\r4]")
        `shouldBe` "event: next\ndata: {\"data\":[1, 2,  3, 4]}\n\n"
    it "encodes execution errors as results, which do not end the operation" $ do
      encodeSSE (SMNext $ DataMsg opId $ Left $ GQExecError [J.pairs $ J.pair "message" $ J.text "x"])
        `shouldBe` "event: next\ndata: {\"data\":null,\"errors\":[{\"message\":\"x\"}]}\n\n"
    it "ends the operation after an error" $ do
      encodeSSE (SMErr $ ErrorMsg opId $ J.pairs $ J.pair "errors" $ J.list J.text ["x"])
        `shouldBe` "event: next\ndata: {\"errors\":[\"x\"]}\n\nevent: complete\ndata: \n\n"
    it "sends data with complete, which EventSource needs to dispatch it" $ do
      encodeSSE (SMComplete $ CompletionMsg opId) `shouldBe` "event: complete\ndata: \n\n"

  describe "keepAliveComment" $ do
    it "is a comment, so that clients ignore it" $ do
      keepAliveComment `shouldBe` ":\n\n"

  let message isFinal bytes = WS.WSQueueResponse bytes Nothing (pure 0) isFinal
      never = STM.retry
      elapsed micros = do
        done <- STM.registerDelay micros
        pure $ STM.readTVar done >>= STM.check

  describe "forwardMessages" $ do
    let run keepAlive closed messages = do
          sent <- newIORef []
          queue <- STM.newTQueueIO
          STM.atomically $ traverse_ (STM.writeTQueue queue) messages
          forwardMessages (\bytes -> modifyIORef' sent (bytes :)) keepAlive closed (STM.readTQueue queue)
          reverse <$> readIORef sent
    it "stops after the final message" $ do
      run 1_000_000 never [message False "a", message True "b", message False "c"] `shouldReturn` ["a", "b"]
    it "stops when the connection is closed, although more messages are queued" $ do
      run 1_000_000 (pure ()) [message False "a"] `shouldReturn` []
    it "keeps an idle connection alive until it is closed" $ do
      closed <- elapsed 350_000
      keepAlives <- run 100_000 closed []
      keepAlives `shouldSatisfy` \ks -> length ks >= 2 && all (== keepAliveComment) ks
    it "fails when the connection is closed during a write, without waiting for it" $ do
      closed <- elapsed 200_000
      let send _ = sleep 60
      result <- timeout 5_000_000 $ try $ forwardMessages send 1_000_000 closed $ pure $ message True "a"
      result `shouldBe` Just (Left ThreadKilled)

  describe "closeOnExpiry" $ do
    it "closes the connection at the given time" $ do
      expiry <- addUTCTime 0.2 <$> getCurrentTime
      timeout 5_000_000 (closeOnExpiry (Just expiry) never STM.atomically) `shouldReturn` Just ()
      getCurrentTime >>= (`shouldSatisfy` (>= expiry))

  describe "followOperation" $ do
    let run starter closed messages = do
          sent <- newIORef []
          queue <- STM.newTQueueIO
          STM.atomically $ traverse_ (STM.writeTQueue queue) messages
          result <-
            timeout 5_000_000
              $ A.withAsync starter
              $ \operation ->
                try @IOException
                  $ followOperation operation (\bytes -> modifyIORef' sent (bytes :)) 1_000_000 closed (STM.readTQueue queue)
          (result,) . reverse <$> readIORef sent
    it "sends what is queued before it fails with the operation" $ do
      run (throwIO $ userError "oops") never [message False "a"] `shouldReturn` (Just $ Left $ userError "oops", ["a"])
    it "lets the operation finish after the final message" $ do
      finished <- newIORef False
      run (sleep 0.2 >> writeIORef finished True) never [message True "a"] `shouldReturn` (Just $ Right (), ["a"])
      readIORef finished `shouldReturn` True
    it "does not wait for the operation once the connection is closed" $ do
      closed <- elapsed 200_000
      run (sleep 60) closed [message True "a"] `shouldReturn` (Just $ Right (), ["a"])
