{-# LANGUAGE OverloadedStrings #-}

-- | @lask otel serve@ and @lask otel stop@ (spec 11.13): a local trace
-- viewer to send the trace of a run to (12.10). It runs Grafana's
-- all-in-one OpenTelemetry image on the container engine — an OTLP
-- collector, Tempo and Grafana — in the foreground until it is
-- stopped, or in the background until @lask otel stop@, and it is
-- removed as it stops.
module Command.Lask.Otel
  ( cmdOtelServe,
    cmdOtelStop,
    otelImage,
    otelContainerName,
    otelLabel,
    tracesUrl,
    logsUrl,
  )
where

import Command.Lask.Options (OtelServeOpts (..))
import Control.Concurrent (forkIO, myThreadId, throwTo)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Exception (Exception, IOException, catch, finally, try)
import Control.Monad (unless, void, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Language.Lask.ErrorCode (ErrorCode (..), codeText)
import Language.Lask.Runtime.Container (ContainerBackend (..), engineName, resolveBackend)
import Network.HTTP.Types (urlEncode)
import System.Exit (ExitCode (..), exitWith)
import System.IO (Handle, hFlush, hIsEOF, stderr, stdout)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)
import System.Process
import System.Timeout (timeout)

-- | Pinned, as every image lask runs is: the server is the same on
-- every machine.
otelImage :: Text
otelImage = "grafana/otel-lgtm:0.41.2@sha256:79dbbe04d810bfe93fd0310610a1643ba4ed420e7432143a810e71e9cba2541e"

otelContainerName :: Text
otelContainerName = "lask-otel"

-- | The label the container is run with, so that @stop@ stops lask's
-- viewer and not another container that happens to have its name.
otelLabel :: Text
otelLabel = "io.lask.server=otel"

data Stop = Stop
  deriving (Show)

instance Exception Stop

cmdOtelServe :: OtelServeOpts -> IO ()
cmdOtelServe o = do
  exe <- reachableEngine
  up <- isRunning exe
  when up $
    failWith (otelContainerName <> " is already running; `lask otel stop` stops it")
  ensureImage
  say ("starting " <> otelContainerName <> " (Grafana, Tempo and an OTLP collector)")
  -- The last lines the container wrote, to show if it does not start.
  recent <- newIORef []
  ready <- newEmptyMVar
  let watch h = drain h $ \l -> do
        remember recent l
        -- The image says so once every part of it is up; each part
        -- says it is up too, before that.
        when ("LGTM stack are up and running" `T.isInfixOf` l) (void (tryPutMVar ready True))
      -- Read what the process writes, and wait until it is up. It ended
      -- without being up only once all it wrote has been read: the
      -- line that says so may be among its last.
      supervise mOut mErr ph = do
        drained <- mapM (\h -> do d <- newEmptyMVar; _ <- forkIO (watch h `finally` putMVar d ()); pure d) (catMaybes [mOut, mErr])
        _ <- forkIO (mapM_ takeMVar drained >> waitForProcess ph >> void (tryPutMVar ready False))
        timeout (300 * 1000000) (takeMVar ready)
      pipes c = c {std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe}
  withStopSignals $
    if otelDetach o
      then do
        (code, _, err) <- readProcessWithExitCode exe (runArgs True) ""
        unless (code == ExitSuccess) $
          failWith ("the server did not start:\n" <> indent (T.lines (T.pack err)))
        -- Its output, followed until it is up; the container is not
        -- this process's, so following it may end without stopping it.
        outcome <- try $ withCreateProcess (pipes (proc exe ["logs", "-f", T.unpack otelContainerName])) $ \_ mOut mErr ph -> do
          supervise mOut mErr ph
        case outcome of
          Left Stop -> stopping exe
          Right (Just True) -> printBanner (banner o True)
          Right (Just False) -> stopContainer exe >> failRecent recent "the server did not start"
          Right Nothing -> stopContainer exe >> failRecent recent "the server did not start within 5 minutes"
      else withCreateProcess (pipes (proc exe (runArgs False))) $ \_ mOut mErr ph -> do
        outcome <- try $ do
          started <- supervise mOut mErr ph
          case started of
            Just True -> do
              printBanner (banner o False)
              code <- waitForProcess ph
              -- Stopped by `lask otel stop`, which ends it as a signal
              -- does; anything else is not how it is meant to end.
              if stoppedBySignal code
                then say ("stopped " <> otelContainerName)
                else failRecent recent ("the server stopped (" <> T.pack (show code) <> ")")
            Just False -> failRecent recent "the server did not start"
            Nothing -> do
              stopContainer exe
              failRecent recent "the server did not start within 5 minutes"
        case outcome of
          Left Stop -> stopping exe >> void (waitForProcess ph)
          Right () -> pure ()
  where
    port p inner = ["-p", "127.0.0.1:" <> show p <> ":" <> show (inner :: Int)]
    runArgs detached =
      ["run"]
        <> ["-d" | detached]
        <> ["--rm", "--name", T.unpack otelContainerName, "--label", T.unpack otelLabel]
        <> port (otelUiPort o) 3000
        <> port (otelOtlpPort o) 4318
        <> [T.unpack otelImage]
    stoppedBySignal code = code `elem` [ExitSuccess, ExitFailure 143, ExitFailure 137]
    stopping exe = do
      say ("stopping " <> otelContainerName)
      stopContainer exe

cmdOtelStop :: IO ()
cmdOtelStop = do
  exe <- reachableEngine
  up <- isRunning exe
  if not up
    then say (otelContainerName <> " is not running")
    else do
      (code, _, err) <- readProcessWithExitCode exe stopArgs ""
      unless (code == ExitSuccess) $
        failWith ("cannot stop " <> otelContainerName <> ": " <> T.strip (T.pack err))
      say ("stopped " <> otelContainerName)

-- | The client of the engine, once it answers.
reachableEngine :: IO FilePath
reachableEngine = do
  backend <- resolveBackend
  cbReachable backend >>= either (failWith . ((cbDaemon backend <> " cannot be reached: ") <>)) pure
  pure (T.unpack (engineName (cbEngine backend)))

-- | Pull the image when the engine does not have it. It is the one
-- image lask pulls outside @sync@: it belongs to lask, not a project.
ensureImage :: IO ()
ensureImage = do
  backend <- resolveBackend
  present <- cbImageExists backend otelImage
  unless present $ do
    say ("pulling " <> otelImage)
    cbPull backend (say . ("  " <>)) Nothing otelImage
      >>= either (failWith . (("cannot pull " <> otelImage <> ": ") <>)) pure

-- | Whether lask's viewer is running: a container of its name and
-- label.
isRunning :: FilePath -> IO Bool
isRunning exe = do
  r <-
    try (readProcessWithExitCode exe ["ps", "--filter", "label=" <> T.unpack otelLabel, "--filter", "name=^" <> T.unpack otelContainerName <> "$", "--format", "{{.Names}}"] "") ::
      IO (Either IOException (ExitCode, String, String))
  case r of
    Right (ExitSuccess, out, _) -> pure (otelContainerName `elem` map T.strip (T.lines (T.pack out)))
    Right (_, _, err) -> failWith ("cannot list the containers: " <> T.strip (T.pack err))
    Left e -> failWith ("cannot list the containers: " <> T.pack (show e))

stopArgs :: [String]
stopArgs = ["stop", "-t", "5", T.unpack otelContainerName]

stopContainer :: FilePath -> IO ()
stopContainer exe = void (try (readProcessWithExitCode exe stopArgs "") :: IO (Either IOException (ExitCode, String, String)))

-- | Turn SIGINT and SIGTERM into 'Stop' on this thread while the action
-- runs.
withStopSignals :: IO a -> IO a
withStopSignals action = do
  main <- myThreadId
  previous <- mapM (\s -> (,) s <$> installHandler s (Catch (throwTo main Stop)) Nothing) [sigINT, sigTERM]
  action `finally` mapM_ (\(s, h) -> void (installHandler s h Nothing)) previous

printBanner :: [Text] -> IO ()
printBanner ls = mapM_ TIO.putStrLn ls >> hFlush stdout

-- | What to open, what to send there, and how to stop it.
banner :: OtelServeOpts -> Bool -> [Text]
banner o detached =
  [ "Grafana:    http://localhost:" <> T.pack (show (otelUiPort o)),
    "OTLP/HTTP:  " <> otlp,
    "",
    "The traces of lask runs:",
    "  " <> tracesUrl (otelUiPort o),
    "The logs of lask runs:",
    "  " <> logsUrl (otelUiPort o),
    "",
    "Send the trace of a run:",
    "  lask run --otlp-endpoint " <> otlp <> " <function>",
    "or of every run in this shell:",
    "  export OTEL_EXPORTER_OTLP_ENDPOINT=" <> otlp,
    "",
    if detached
      then "Run `lask otel stop` to stop the server and remove it."
      else "Press Ctrl-C, or run `lask otel stop`, to stop the server and remove it."
  ]
  where
    otlp = "http://localhost:" <> T.pack (show (otelOtlpPort o))

-- | Grafana's Explore, listing the traces of lask runs in Tempo.
tracesUrl :: Int -> Text
tracesUrl ui =
  exploreUrl ui "{\"a\":{\"datasource\":\"tempo\",\"queries\":[{\"refId\":\"A\",\"datasource\":{\"type\":\"tempo\",\"uid\":\"tempo\"},\"queryType\":\"traceql\",\"query\":\"{resource.service.name=\\\"lask\\\"}\"}],\"range\":{\"from\":\"now-1h\",\"to\":\"now\"}}}"

-- | Grafana's Explore, listing the log lines of lask runs in Loki.
logsUrl :: Int -> Text
logsUrl ui =
  exploreUrl ui "{\"a\":{\"datasource\":\"loki\",\"queries\":[{\"refId\":\"A\",\"datasource\":{\"type\":\"loki\",\"uid\":\"loki\"},\"expr\":\"{service_name=\\\"lask\\\"}\"}],\"range\":{\"from\":\"now-1h\",\"to\":\"now\"}}}"

exploreUrl :: Int -> Text -> Text
exploreUrl ui panes =
  "http://localhost:" <> T.pack (show ui) <> "/explore?schemaVersion=1&panes=" <> enc panes
  where
    enc = TE.decodeUtf8 . urlEncode True . TE.encodeUtf8

remember :: IORef [Text] -> Text -> IO ()
remember recent l = atomicModifyIORef' recent (\ls -> (take 20 (l : ls), ()))

drain :: Handle -> (Text -> IO ()) -> IO ()
drain h k = loop `catch` \e -> const (pure ()) (e :: IOException)
  where
    loop = do
      eof <- hIsEOF h
      unless eof $ do
        TIO.hGetLine h >>= k
        loop

say :: Text -> IO ()
say = TIO.hPutStrLn stderr

indent :: [Text] -> Text
indent = T.intercalate "\n" . map ("  " <>)

failRecent :: IORef [Text] -> Text -> IO a
failRecent recent msg = do
  ls <- readIORef recent
  failWith (msg <> if null ls then "" else ":\n" <> indent (reverse ls))

-- | An I/O failure (spec 11.3): exit code 3.
failWith :: Text -> IO a
failWith msg = do
  TIO.hPutStrLn stderr (codeText EIoEnvResolve <> ": " <> msg)
  exitWith (ExitFailure 3)
