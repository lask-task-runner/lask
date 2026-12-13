-- | Cancellation scopes (spec 15.7): what a body starts with @async@,
-- however deeply, is cancelled with it.
module Language.Lask.Runtime.CancelScopeSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (poll, wait)
import Control.Exception (onException)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Language.Lask.Runtime.CancelScope
import Language.Lask.Runtime.Value (Value (..))
import Test.Hspec

-- | A computation that waits a second, recording whether it was
-- stopped first.
sleeper :: IORef [String] -> String -> IO Value
sleeper seen tag = do
  threadDelay 1000000 `onException` atomicModifyIORef' seen (\xs -> (xs <> ["stop " <> tag], ()))
  atomicModifyIORef' seen (\xs -> (xs <> ["end " <> tag], ()))
  pure VVoid

spec :: Spec
spec = describe "cancellation scopes" . before newScopes $ do
  it "cancels what was started inside it" $ \sc -> do
    seen <- newIORef []
    withScope sc $ \sid -> do
      _ <- spawnInScopes sc (sleeper seen "a")
      threadDelay 20000
      members <- cancelScope sc sid
      length members `shouldBe` 1
    readIORef seen `shouldReturn` ["stop a"]

  it "cancels what a computation started inside it started in turn" $ \sc -> do
    seen <- newIORef []
    withScope sc $ \sid -> do
      outer <- spawnInScopes sc $ do
        inner <- spawnInScopes sc (sleeper seen "inner")
        wait inner
      threadDelay 20000
      _ <- cancelScope sc sid
      _ <- poll outer
      pure ()
    threadDelay 50000
    readIORef seen `shouldReturn` ["stop inner"]

  it "leaves alone what was started outside it" $ \sc -> do
    seen <- newIORef []
    outside <- spawnInScopes sc (sleeper seen "outside")
    withScope sc $ \sid -> do
      _ <- spawnInScopes sc (sleeper seen "inside")
      threadDelay 20000
      _ <- cancelScope sc sid
      pure ()
    _ <- wait outside
    readIORef seen `shouldReturn` ["stop inside", "end outside"]

  it "cancels an inner scope's members with the outer one, and not the reverse" $ \sc -> do
    seen <- newIORef []
    withScope sc $ \outerId -> do
      _ <- spawnInScopes sc (sleeper seen "outer")
      withScope sc $ \innerId -> do
        _ <- spawnInScopes sc (sleeper seen "inner")
        threadDelay 20000
        _ <- cancelScope sc innerId
        threadDelay 20000
        readIORef seen `shouldReturn` ["stop inner"]
      _ <- cancelScope sc outerId
      pure ()
    readIORef seen `shouldReturn` ["stop inner", "stop outer"]

  it "has no members once it is closed" $ \sc -> do
    sid <- withScope sc $ \sid -> do
      a <- spawnInScopes sc (pure VVoid)
      _ <- wait a
      pure sid
    length <$> cancelScope sc sid `shouldReturn` 0

  it "lets a member that has finished be cancelled without effect" $ \sc ->
    withScope sc $ \sid -> do
      a <- spawnInScopes sc (pure (VBool True))
      _ <- wait a
      _ <- cancelScope sc sid
      r <- poll a
      isJust r `shouldBe` True

  -- Two runs in one process, even on one thread (issue #285).
  it "does not take in what another run starts" $ \sc -> do
    seen <- newIORef []
    other <- newScopes
    withScope sc $ \sid -> do
      a <- spawnInScopes other (sleeper seen "other")
      members <- cancelScope sc sid
      length members `shouldBe` 0
      _ <- wait a
      pure ()
    readIORef seen `shouldReturn` ["end other"]
