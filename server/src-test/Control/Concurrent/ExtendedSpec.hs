module Control.Concurrent.ExtendedSpec
  ( spec,
  )
where

import Control.Concurrent.Extended qualified as C
import Control.Concurrent.STM qualified as STM
import Hasura.Prelude
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = do
  describe "forConcurrentlyEIO" $ do
    it "chunks correctly" $ do
      for_ [1, 2, 3, 4, 5] $ \chunkSize -> do
        out <- runExceptT $ C.forConcurrentlyEIO chunkSize [pure 1, pure 2, pure 3, pure 4] id
        out `shouldBe` (Right [1, 2, 3, 4] :: Either Int [Int])

    it "behaves like ExceptT" $ do
      for_ [1, 2, 3, 4, 5] $ \chunkSize -> do
        out <- runExceptT $ C.forConcurrentlyEIO chunkSize [pure 1, throwError 2, throwError 3, pure 4] id
        out `shouldBe` (Left 2 :: Either Int [Int])

  describe "forBoundedConcurrentlyEIO" $ do
    it "preserves order" $ do
      for_ [1, 2, 3, 4, 5] $ \numThreads -> do
        out <- runExceptT $ C.forBoundedConcurrentlyEIO numThreads [pure 1, pure 2, pure 3, pure 4] id
        out `shouldBe` (Right [1, 2, 3, 4] :: Either Int [Int])

    it "behaves like ExceptT" $ do
      for_ [1, 2, 3, 4, 5] $ \numThreads -> do
        out <- runExceptT $ C.forBoundedConcurrentlyEIO numThreads [pure 1, throwError 2, throwError 3, pure 4] id
        out `shouldBe` (Left 2 :: Either Int [Int])

    it "runs n items at the same time" $ do
      -- Every item waits until n items have started. This only terminates if
      -- n items run at the same time.
      let n = 4 :: Int
      started <- STM.newTVarIO (0 :: Int)
      let item = liftIO $ do
            STM.atomically $ STM.modifyTVar' started (+ 1)
            STM.atomically $ do
              count <- STM.readTVar started
              unless (count >= n) STM.retry
      out <- timeout 10000000 $ runExceptT $ C.forBoundedConcurrentlyEIO n (replicate (2 * n) item) id
      out `shouldBe` (Just (Right (replicate (2 * n) ())) :: Maybe (Either () [()]))

    it "runs at most n items at the same time" $ do
      let n = 2 :: Int
      running <- STM.newTVarIO (0 :: Int)
      maxRunning <- STM.newTVarIO (0 :: Int)
      let item = liftIO $ do
            STM.atomically $ do
              count <- (+ 1) <$> STM.readTVar running
              STM.writeTVar running count
              STM.modifyTVar' maxRunning (max count)
            C.sleep 0.01
            STM.atomically $ STM.modifyTVar' running (subtract 1)
      out <- runExceptT $ C.forBoundedConcurrentlyEIO n (replicate 8 item) id
      out `shouldBe` (Right (replicate 8 ()) :: Either () [()])
      STM.readTVarIO maxRunning `shouldReturn` n
