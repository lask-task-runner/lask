{-# LANGUAGE OverloadedStrings #-}

-- | The logs of a run, exported over OTLP (spec 12.11), each record
-- with the trace and the span it belongs to (12.10).
module Cli.LogExportSpec (spec) where

import qualified Data.Aeson as A
import Data.List (isInfixOf, sort)
import qualified Data.Text as T
import Support.FakeCollector
import Support.Harness
import Test.Hspec

src :: String
src =
  "token!!: String = \"s3cr3t-value-123\"\n\
  \build() = do {\n\
  \  log(concat(\"building with \", token))\n\
  \  $[#local] sh -c \"echo out #{token}; echo err 1>&2\"\n\
  \}\n\
  \all() = do {\n\
  \  build()\n\
  \  \"done\"\n\
  \}\n\
  \bad() = $[#local] sh -c \"exit 3\"\n\
  \loose(): String = do {\n\
  \  h = async $[#local] sh -c \"exit 4\"\n\
  \  \"ok\"\n\
  \}\n"

spec :: Spec
spec = beforeAll findLask $ describe "log export (spec 12.11)" $ do
  it "sends the command log and the lines of log, each with its span" $ \lask ->
    withFakeCollectorLogs $ \url spansOf logsOf -> withProject [("main.lask", src)] $ \dir -> do
      r <- runLask lask dir ["run", "--otlp-endpoint", url, "all"] ""
      resExit r `shouldBe` 0
      (spans, _) <- spansOf
      (logs, _) <- logsOf
      let spanNamed n = [csSpanId s | s <- spans, csName s == n]
          bodies = map clgBody logs
          withBody b = [l | l <- logs, clgBody l == b]
      [buildSpan] <- pure (spanNamed "build")
      [commandSpan] <- pure [csSpanId s | s <- spans, T.isPrefixOf "$ " (csName s)]
      -- The line of log, from the call it was written in.
      [logLine] <- pure (withBody "building with ***")
      clgSpanId logLine `shouldBe` buildSpan
      logAttrText "lask.function" logLine `shouldBe` Just "all"
      -- The command's lines, from its span: the start line first and
      -- the exit line last; its stdout and stderr come through two
      -- pipes, so they may be relayed in either order.
      let commandLines = [l | l <- logs, clgSpanId l == commandSpan]
          streamOf b = [logAttrText "log.iostream" l | l <- commandLines, clgBody l == b]
      map clgBody (take 1 commandLines) `shouldBe` ["$ sh -c \"echo out ***; echo err 1>&2\""]
      map clgBody (drop 3 commandLines) `shouldBe` ["exit 0"]
      sort (map clgBody (take 2 (drop 1 commandLines))) `shouldBe` ["err", "out ***"]
      streamOf "out ***" `shouldBe` [Just "stdout"]
      streamOf "err" `shouldBe` [Just "stderr"]
      map clgSeverity commandLines `shouldBe` replicate 4 "info"
      -- All in the run's trace, and masked as stderr is (12.8).
      map clgTraceId logs `shouldSatisfy` all (`elem` map csTraceId (take 1 spans))
      show bodies `shouldNotSatisfy` isInfixOf "s3cr3t-value-123"

  it "sends the diagnostic a failed run ends with, and a failed exit as a warning" $ \lask ->
    withFakeCollectorLogs $ \url spansOf logsOf -> withProject [("main.lask", src)] $ \dir -> do
      r <- runLaskEnv lask dir [("OTEL_EXPORTER_OTLP_ENDPOINT", url)] ["run", "bad"] ""
      resExit r `shouldBe` 3
      (spans, _) <- spansOf
      (logs, _) <- logsOf
      [root] <- pure [s | s <- spans, csName s == "lask run bad"]
      [exitLine] <- pure [l | l <- logs, clgBody l == "exit 3"]
      clgSeverity exitLine `shouldBe` "warn"
      lookup "process.exit.code" (clgAttrs exitLine) `shouldBe` Just (A.object [("intValue", "3")])
      [diagnostic] <- pure [l | l <- logs, clgSeverity l == "error"]
      clgSpanId diagnostic `shouldBe` csSpanId root
      logAttrText "lask.error.code" diagnostic `shouldBe` Just "E-RUNTIME-COMMAND-NONZERO"
      logAttrText "lask.stage" diagnostic `shouldBe` Just "runtime"
      clgBody diagnostic `shouldSatisfy` T.isPrefixOf "E-RUNTIME-COMMAND-NONZERO: "

  it "sends a never-awaited async's advisory as a warning" $ \lask ->
    withFakeCollectorLogs $ \url _ logsOf -> withProject [("main.lask", src)] $ \dir -> do
      _ <- runLask lask dir ["eval", "--otlp-endpoint", url, "loose"] ""
      (logs, _) <- logsOf
      [advisory] <- pure [l | l <- logs, logAttrText "lask.error.code" l == Just "W-ASYNC-UNAWAITED"]
      clgSeverity advisory `shouldBe` "warn"
      clgBody advisory `shouldSatisfy` T.isPrefixOf "W-ASYNC-UNAWAITED: the async at main.lask:12:7 was never awaited"

  it "sends no logs under OTEL_LOGS_EXPORTER=none, and still the trace" $ \lask ->
    withFakeCollectorLogs $ \url spansOf logsOf -> withProject [("main.lask", src)] $ \dir -> do
      _ <- runLaskEnv lask dir [("OTEL_EXPORTER_OTLP_ENDPOINT", url), ("OTEL_LOGS_EXPORTER", "none")] ["run", "all"] ""
      (spans, _) <- spansOf
      (logs, _) <- logsOf
      spans `shouldSatisfy` (not . null)
      length logs `shouldBe` 0

  it "sends the logs alone to OTEL_EXPORTER_OTLP_LOGS_ENDPOINT, with its headers" $ \lask ->
    withFakeCollectorLogs $ \url spansOf logsOf -> withProject [("main.lask", src)] $ \dir -> do
      _ <-
        runLaskEnv
          lask
          dir
          [("OTEL_EXPORTER_OTLP_LOGS_ENDPOINT", url <> "/v1/logs"), ("OTEL_EXPORTER_OTLP_LOGS_HEADERS", "x-token=abc")]
          ["run", "all"]
          ""
      (spans, _) <- spansOf
      (logs, headers) <- logsOf
      length spans `shouldBe` 0
      logs `shouldSatisfy` (not . null)
      map (lookup "x-token") headers `shouldSatisfy` all (== Just "abc")

  it "warns when the logs cannot be sent, and the run is unaffected" $ \lask ->
    withProject [("main.lask", src)] $ \dir -> do
      r <- runLaskEnv lask dir [("OTEL_EXPORTER_OTLP_LOGS_ENDPOINT", "http://127.0.0.1:9/v1/logs")] ["eval", "all"] ""
      resExit r `shouldBe` 0
      resOut r `shouldBe` "\"done\"\n"
      resErr r `shouldSatisfy` isInfixOf "W-OBS-EXPORT: could not send the logs to http://127.0.0.1:9/v1/logs"
