{-# LANGUAGE OverloadedStrings #-}

-- | The servers: the language server and the trace viewer (spec 11.1,
-- 11.13).
module Cli.ServersSpec (spec) where

import Data.List (isInfixOf, isPrefixOf)
import Support.Harness
import System.Directory (doesFileExist, getTemporaryDirectory)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (WriteMode), hClose, hGetLine, openFile)
import System.Posix.Signals (sigINT, signalProcess)
import System.Process
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = beforeAll findLask $ do
  describe "lsp serve (spec 11.13)" $ do
    it "starts the language server, and serve, its former name, is no command" $ \lask -> do
      tmp <- getTemporaryDirectory
      -- The server ends with its input.
      named <- runLask lask tmp ["lsp", "serve"] ""
      resExit named `shouldBe` 0
      former <- runLask lask tmp ["serve"] ""
      resExit former `shouldBe` 4
      resErr former `shouldSatisfy` isInfixOf "Invalid argument `serve'"
    it "lists lsp and otel in the help, and not serve" $ \lask -> do
      tmp <- getTemporaryDirectory
      r <- runLask lask tmp ["--help"] ""
      resExit r `shouldBe` 0
      resOut r `shouldSatisfy` isInfixOf "  lsp "
      resOut r `shouldSatisfy` isInfixOf "  otel "
      resOut r `shouldNotSatisfy` isInfixOf "  serve "

  describe "otel serve (spec 11.13)" $ do
    it "pulls and runs the viewer on local ports, and stops and removes it on SIGINT" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        (out, ph) <- startLask lask engineEnv ["otel", "serve", "--ui-port", "13000"]
        banner <- timeout 20000000 (readUntil out ("Ctrl-C" `isInfixOf`))
        banner `shouldSatisfy` maybe False (any ("Grafana:    http://localhost:13000" `isPrefixOf`))
        banner `shouldSatisfy` maybe False (any ("export OTEL_EXPORTER_OTLP_ENDPOINT=http://localhost:4318" `isInfixOf`))
        banner `shouldSatisfy` maybe False (elem "The logs of lask runs:")
        Just pid <- getPid ph
        signalProcess sigINT pid
        code <- timeout 20000000 (waitForProcess ph)
        hClose out
        show code `shouldBe` "Just ExitSuccess"
        cs <- calls state
        cs `shouldSatisfy` any ("pull grafana/otel-lgtm:" `isPrefixOf`)
        cs `shouldSatisfy` any ("run --rm --name lask-otel --label io.lask.server=otel -p 127.0.0.1:13000:3000 -p 127.0.0.1:4318:4318 grafana/otel-lgtm:" `isPrefixOf`)
        cs `shouldSatisfy` elem "stop -t 5 lask-otel"
    it "ends with exit code 0 when otel stop stops it" $ \lask ->
      withFakeDocker $ \_ engineEnv -> do
        (out, ph) <- startLask lask engineEnv ["otel", "serve"]
        _ <- timeout 20000000 (readUntil out ("Ctrl-C" `isInfixOf`))
        tmp <- getTemporaryDirectory
        stopped <- runLaskEnv lask tmp engineEnv ["otel", "stop"] ""
        resExit stopped `shouldBe` 0
        resErr stopped `shouldSatisfy` isInfixOf "stopped lask-otel"
        code <- timeout 20000000 (waitForProcess ph)
        hClose out
        show code `shouldBe` "Just ExitSuccess"
    it "leaves the viewer running under --detach once it is up" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        tmp <- getTemporaryDirectory
        r <- runLaskEnv lask tmp engineEnv ["otel", "serve", "--detach"] ""
        resExit r `shouldBe` 0
        resOut r `shouldSatisfy` isInfixOf "Grafana:    http://localhost:3000"
        resOut r `shouldSatisfy` isInfixOf "lask otel stop"
        cs <- calls state
        cs `shouldSatisfy` any ("run -d --rm --name lask-otel --label io.lask.server=otel " `isPrefixOf`)
        cs `shouldSatisfy` elem "logs -f lask-otel"
        cs `shouldNotSatisfy` elem "stop -t 5 lask-otel"
    it "stops a detached viewer that does not come up, and reports what it wrote" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        writeFile (state </> "otel-dies") ""
        tmp <- getTemporaryDirectory
        r <- runLaskEnv lask tmp engineEnv ["otel", "serve", "-d"] ""
        resExit r `shouldBe` 3
        resErr r `shouldSatisfy` isInfixOf "E-IO-ENV-RESOLVE: the server did not start"
        resErr r `shouldSatisfy` isInfixOf "cannot bind"
        cs <- calls state
        cs `shouldSatisfy` elem "stop -t 5 lask-otel"
    it "does not start a second viewer" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        writeFile (state </> "otel-running") ""
        tmp <- getTemporaryDirectory
        r <- runLaskEnv lask tmp engineEnv ["otel", "serve"] ""
        resExit r `shouldBe` 3
        resErr r `shouldSatisfy` isInfixOf "E-IO-ENV-RESOLVE: lask-otel is already running; `lask otel stop` stops it"
        cs <- calls state
        cs `shouldNotSatisfy` any ("run " `isPrefixOf`)
    it "reports a viewer that does not start, with what it wrote, as an I/O failure" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        writeFile (state </> "otel-fails") "Bind for 127.0.0.1:3000 failed: port is already allocated\n"
        tmp <- getTemporaryDirectory
        r <- runLaskEnv lask tmp engineEnv ["otel", "serve"] ""
        resExit r `shouldBe` 3
        resErr r `shouldSatisfy` isInfixOf "E-IO-ENV-RESOLVE: the server did not start"
        resErr r `shouldSatisfy` isInfixOf "port is already allocated"
    it "fails when the container engine cannot be reached" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        writeFile (state </> "daemon-down") ""
        tmp <- getTemporaryDirectory
        r <- runLaskEnv lask tmp engineEnv ["otel", "serve"] ""
        resExit r `shouldBe` 3
        resErr r `shouldSatisfy` isInfixOf "E-IO-ENV-RESOLVE"

  describe "otel stop (spec 11.13)" $ do
    it "stops a detached viewer" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        tmp <- getTemporaryDirectory
        started <- runLaskEnv lask tmp engineEnv ["otel", "serve", "--detach"] ""
        resExit started `shouldBe` 0
        r <- runLaskEnv lask tmp engineEnv ["otel", "stop"] ""
        resExit r `shouldBe` 0
        resErr r `shouldSatisfy` isInfixOf "stopped lask-otel"
        doesFileExist (state </> "stopped-lask-otel") `shouldReturn` True
    it "succeeds, saying so, when no viewer is running" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        tmp <- getTemporaryDirectory
        r <- runLaskEnv lask tmp engineEnv ["otel", "stop"] ""
        resExit r `shouldBe` 0
        resErr r `shouldSatisfy` isInfixOf "lask-otel is not running"
        cs <- calls state
        cs `shouldNotSatisfy` any ("stop " `isPrefixOf`)
    it "fails when the container engine cannot be reached" $ \lask ->
      withFakeDocker $ \state engineEnv -> do
        writeFile (state </> "daemon-down") ""
        tmp <- getTemporaryDirectory
        r <- runLaskEnv lask tmp engineEnv ["otel", "stop"] ""
        resExit r `shouldBe` 3
        resErr r `shouldSatisfy` isInfixOf "E-IO-ENV-RESOLVE"
  where
    startLask :: FilePath -> [(String, String)] -> [String] -> IO (Handle, ProcessHandle)
    startLask lask engineEnv args = do
      tmp <- getTemporaryDirectory
      base <- getEnvironment
      -- Its stderr goes nowhere rather than to a pipe no one reads:
      -- a pipe whose handle the test drops is closed once that handle
      -- is collected, and what lask writes there next ends it with
      -- SIGPIPE (exit code -13).
      sink <- openFile "/dev/null" WriteMode
      (_, Just out, _, ph) <-
        createProcess
          (proc lask args)
            { cwd = Just tmp,
              env = Just (engineEnv <> [(k, v) | (k, v) <- base, k `notElem` map fst engineEnv]),
              std_out = CreatePipe,
              std_err = UseHandle sink
            }
      pure (out, ph)
    -- Read stdout up to the line that says how to stop the server.
    readUntil h done = go []
      where
        go acc = do
          l <- hGetLine h
          let acc' = acc <> [l]
          if done l then pure acc' else go acc'
