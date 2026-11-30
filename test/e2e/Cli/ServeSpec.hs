{-# LANGUAGE OverloadedStrings #-}

-- | lask serve: the language server and the trace viewer (spec 11.1,
-- 11.13).
module Cli.ServeSpec (spec) where

import Data.List (isInfixOf, isPrefixOf)
import Support.Harness
import System.Directory (getTemporaryDirectory)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO (hGetLine)
import System.Posix.Signals (sigINT, signalProcess)
import System.Process
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = beforeAll findLask $ do
  describe "serve (spec 11.1)" $ do
    it "starts the language server with or without lsp" $ \lask -> do
      tmp <- getTemporaryDirectory
      -- The same server either way: it ends with its input.
      bare <- runLask lask tmp ["serve"] ""
      named <- runLask lask tmp ["serve", "lsp"] ""
      (resExit named, resOut named, resErr named) `shouldBe` (resExit bare, resOut bare, resErr bare)
    it "lists its servers in its help" $ \lask -> do
      tmp <- getTemporaryDirectory
      r <- runLask lask tmp ["serve", "--help"] ""
      resExit r `shouldBe` 0
      resOut r `shouldSatisfy` isInfixOf "lsp"
      resOut r `shouldSatisfy` isInfixOf "otel"

  describe "serve otel (spec 11.13)" $ do
    it "pulls and runs the viewer on local ports, and stops and removes it on SIGINT" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        tmp <- getTemporaryDirectory
        base <- getEnvironment
        (_, Just out, _, ph) <-
          createProcess
            (proc lask ["serve", "otel", "--ui-port", "13000"])
              { cwd = Just tmp,
                env = Just (engineEnv <> [(k, v) | (k, v) <- base, k `notElem` map fst engineEnv]),
                std_out = CreatePipe,
                std_err = CreatePipe
              }
        banner <- timeout 20000000 (readUntil out ("Ctrl-C" `isInfixOf`))
        banner `shouldSatisfy` maybe False (any ("Grafana:    http://localhost:13000" `isPrefixOf`))
        banner `shouldSatisfy` maybe False (any ("export OTEL_EXPORTER_OTLP_ENDPOINT=http://localhost:4318" `isInfixOf`))
        Just pid <- getPid ph
        signalProcess sigINT pid
        code <- timeout 20000000 (waitForProcess ph)
        show code `shouldBe` "Just ExitSuccess"
        cs <- calls state
        cs `shouldSatisfy` any ("pull grafana/otel-lgtm:" `isPrefixOf`)
        cs `shouldSatisfy` any (\c -> "run --rm --name lask-otel -p 127.0.0.1:13000:3000 -p 127.0.0.1:4318:4318 grafana/otel-lgtm:" `isPrefixOf` c)
        cs `shouldSatisfy` elem "stop -t 5 lask-otel"
    it "reports a viewer that does not start, with what it wrote, as an I/O failure" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        writeFile (state </> "otel-fails") "Bind for 127.0.0.1:3000 failed: port is already allocated\n"
        tmp <- getTemporaryDirectory
        r <- runLaskEnv lask tmp engineEnv ["serve", "otel"] ""
        resExit r `shouldBe` 3
        resErr r `shouldSatisfy` isInfixOf "E-IO-ENV-RESOLVE: the server did not start"
        resErr r `shouldSatisfy` isInfixOf "port is already allocated"
    it "fails when the container engine cannot be reached" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        writeFile (state </> "daemon-down") ""
        tmp <- getTemporaryDirectory
        r <- runLaskEnv lask tmp engineEnv ["serve", "otel"] ""
        resExit r `shouldBe` 3
        resErr r `shouldSatisfy` isInfixOf "E-IO-ENV-RESOLVE"
  where
    -- Read stdout up to the line that says how to stop the server.
    readUntil h done = go []
      where
        go acc = do
          l <- hGetLine h
          let acc' = acc <> [l]
          if done l then pure acc' else go acc'
