{-# LANGUAGE OverloadedStrings #-}

-- | @lask serve otel@ (spec 11.13): a local trace viewer to send the
-- trace of a run to (12.10). It runs Grafana's all-in-one OpenTelemetry
-- image on the container engine — an OTLP collector, Tempo and Grafana
-- — until it is stopped, and removes it then.
module Command.Lask.ServeOtel
  ( cmdServeOtel,
    otelImage,
    otelContainerName,
    tracesUrl,
  )
where

import Command.Lask.Options (ServeOtelOpts (..))
import Control.Concurrent (forkIO, myThreadId, throwTo)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (Exception, IOException, catch, finally, try)
import Control.Monad (forM_, unless, void, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Language.Lask.ErrorCode (ErrorCode (..), codeText)
import Language.Lask.Runtime.Container (ContainerBackend (..), engineName, resolveBackend)
import Network.HTTP.Types (urlEncode)
import qualified Data.Text.Encoding as TE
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

data Stop = Stop
  deriving (Show)

instance Exception Stop

cmdServeOtel :: ServeOtelOpts -> IO ()
cmdServeOtel o = do
  backend <- resolveBackend
  cbReachable backend >>= either (failWith . ((cbDaemon backend <> " cannot be reached: ") <>)) pure
  present <- cbImageExists backend otelImage
  unless present $ do
    say ("pulling " <> otelImage)
    cbPull backend (say . ("  " <>)) Nothing otelImage
      >>= either (failWith . (("cannot pull " <> otelImage <> ": ") <>)) pure
  let exe = T.unpack (engineName (cbEngine backend))
      port p inner = ["-p", "127.0.0.1:" <> show p <> ":" <> show (inner :: Int)]
      args =
        ["run", "--rm", "--name", T.unpack otelContainerName]
          <> port (otelUiPort o) 3000
          <> port (otelOtlpPort o) 4318
          <> [T.unpack otelImage]
  say ("starting " <> otelContainerName <> " (Grafana, Tempo and an OTLP collector)")
  -- The last lines the container wrote, to show if it does not start.
  recent <- newIORef []
  ready <- newEmptyMVar
  let remember l = atomicModifyIORef' recent (\ls -> (take 20 (l : ls), ()))
      -- The image says so on stdout once every part of it is up; each
      -- part says it is up too, before that.
      watch h = drain h $ \l -> do
        remember l
        when ("LGTM stack are up and running" `T.isInfixOf` l) (void (tryPutMVar ready True))
      stopContainer = void (try (readProcessWithExitCode exe ["stop", "-t", "5", T.unpack otelContainerName] "") :: IO (Either IOException (ExitCode, String, String)))
  main <- myThreadId
  previous <- mapM (\s -> (,) s <$> installHandler s (Catch (throwTo main Stop)) Nothing) [sigINT, sigTERM]
  let restore = mapM_ (\(s, h) -> void (installHandler s h Nothing)) previous
  flip finally restore $
    withCreateProcess (proc exe args) {std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe} $ \_ mOut mErr ph -> do
      forM_ mOut (forkIO . watch)
      forM_ mErr (forkIO . (`drain` remember))
      _ <- forkIO (waitForProcess ph >> void (tryPutMVar ready False))
      outcome <- try $ do
        up <- timeout (300 * 1000000) (takeMVar ready)
        case up of
          Just True -> do
            mapM_ TIO.putStrLn (banner o)
            hFlush stdout
            code <- waitForProcess ph
            -- It stopped on its own: that is not how it is meant to end.
            failRecent recent ("the server stopped (" <> T.pack (show code) <> ")")
          Just False -> failRecent recent "the server did not start"
          Nothing -> do
            stopContainer
            failRecent recent "the server did not start within 5 minutes"
      case outcome of
        Left Stop -> do
          say ("stopping " <> otelContainerName)
          stopContainer
          void (waitForProcess ph)
        Right () -> pure ()

-- | What to open and what to send there.
banner :: ServeOtelOpts -> [Text]
banner o =
  [ "Grafana:    http://localhost:" <> T.pack (show (otelUiPort o)),
    "OTLP/HTTP:  " <> otlp,
    "",
    "The traces of lask runs:",
    "  " <> tracesUrl (otelUiPort o),
    "",
    "Send the trace of a run:",
    "  lask run --otlp-endpoint " <> otlp <> " <function>",
    "or of every run in this shell:",
    "  export OTEL_EXPORTER_OTLP_ENDPOINT=" <> otlp,
    "",
    "Press Ctrl-C to stop the server and remove it."
  ]
  where
    otlp = "http://localhost:" <> T.pack (show (otelOtlpPort o))

-- | Grafana's Explore, listing the traces of lask runs in Tempo.
tracesUrl :: Int -> Text
tracesUrl ui =
  "http://localhost:"
    <> T.pack (show ui)
    <> "/explore?schemaVersion=1&panes="
    <> enc "{\"a\":{\"datasource\":\"tempo\",\"queries\":[{\"refId\":\"A\",\"datasource\":{\"type\":\"tempo\",\"uid\":\"tempo\"},\"queryType\":\"traceql\",\"query\":\"{resource.service.name=\\\"lask\\\"}\"}],\"range\":{\"from\":\"now-1h\",\"to\":\"now\"}}}"
  where
    enc = TE.decodeUtf8 . urlEncode True . TE.encodeUtf8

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

failRecent :: IORef [Text] -> Text -> IO a
failRecent recent msg = do
  ls <- readIORef recent
  failWith (msg <> if null ls then "" else ":\n" <> T.intercalate "\n" (map ("  " <>) (reverse ls)))

-- | An I/O failure (spec 11.3): exit code 3.
failWith :: Text -> IO a
failWith msg = do
  TIO.hPutStrLn stderr (codeText EIoEnvResolve <> ": " <> msg)
  exitWith (ExitFailure 3)
