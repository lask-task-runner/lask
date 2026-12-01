{-# LANGUAGE OverloadedStrings #-}

-- | What a command that evaluates reports of itself besides its logs:
-- the run summary of @--summary@ (spec 12.9), and the trace and the
-- logs exported over OTLP (12.10, 12.11). All are read off the sinks
-- the run already writes to, and all are finished however the run
-- ends.
module Command.Lask.Observe
  ( resolveTrace,
    Observation (..),
    Severity (..),
    withObservation,
  )
where

import Command.Lask.Options (CommonOpts (..), ObsOpts (..))
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, fromException, throwIO, try)
import Control.Monad (forM, forM_, when)
import Data.List (nub)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Version (showVersion)
import Language.Lask.ErrorCode (AdvisoryCode (..), advisoryText)
import Language.Lask.Obs.CommandLog (CommandLogSink)
import Language.Lask.Obs.Events (EventSink, SpanId, TraceId, newSpanId, newTraceId)
import Language.Lask.Obs.ExecLog (LogSink)
import Language.Lask.Obs.Otlp
import Language.Lask.Obs.OtlpLogs
import Language.Lask.Obs.Summary
import Paths_lask (version)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))

-- | The trace identifier of a run (spec 12.5): @--trace-id@, else the
-- trace of @TRACEPARENT@, whose span the run then continues, else a new
-- one.
resolveTrace :: CommonOpts -> IO (TraceId, Maybe SpanId)
resolveTrace opts = case optTraceId opts of
  Just t -> pure (t, Nothing)
  Nothing -> do
    tp <- lookupEnv "TRACEPARENT"
    case tp >>= parseTraceparent . T.pack of
      Just (t, s) -> pure (t, Just s)
      Nothing -> (\t -> (t, Nothing)) <$> newTraceId

data Observation = Observation
  { -- | Wrap the command execution log sink.
    obCommandLog :: CommandLogSink -> CommandLogSink,
    -- | Wrap the execution event sink.
    obEvents :: EventSink -> EventSink,
    -- | Wrap the sink of @log@, for the lines of a span.
    obExecLog :: LogSink -> Maybe SpanId -> LogSink,
    -- | A diagnostic of the run's end, already masked and written:
    -- its severity, code, stage, and what stderr shows of it.
    obDiagnostic :: Severity -> Text -> Text -> Text -> IO (),
    -- | The span of the run itself, the parent of its first calls.
    obRootSpan :: SpanId,
    -- | The run is being stopped by a signal.
    obInterrupted :: IO ()
  }

-- | Run the rest of a command that evaluates, observed. However it ends
-- — 'exitWith' is an exception, so a failure's exit passes through
-- here, after the failure is reported — the trace is sent and then the
-- summary written, last on stderr.
withObservation ::
  ObsOpts ->
  CommonOpts ->
  (TraceId, Maybe SpanId) ->
  (Text -> IO ()) ->
  -- | The subcommand: @run@, @eval@ or @cmd@.
  Text ->
  Subject ->
  FilePath ->
  (Observation -> IO a) ->
  IO a
withObservation obs opts (traceId, parent) writeErr verb subject modulePath body = do
  sc <- newSummaryCollector
  root <- newSpanId
  env <- getEnvironment
  let (cfg, traceWarnings) = otlpSignalConfigFrom Traces (obsOtlpEndpoint obs) env
      (logsCfg, logWarnings) = otlpSignalConfigFrom Logs (obsOtlpEndpoint obs) env
      ver = T.pack (showVersion version)
  mapM_ (writeErr . advisoryLine opts traceId) (nub (traceWarnings <> logWarnings))
  tracer <- forM cfg $ \c -> newTracer c traceId ver root (RootInfo rootName rootAttrs parent)
  logger <- forM logsCfg $ \c -> newLogger c traceId ver root
  let ob =
        Observation
          { obCommandLog = \s ->
              recordCommands sc . maybe id tracerCommandLog tracer . maybe id loggerCommandLog logger $ s,
            obEvents = maybe id tracerEvents tracer,
            obExecLog = \s sid message -> do
              s message
              forM_ logger $ \l -> loggerExecLog l contextAttrs sid message,
            obDiagnostic = \sev code stage text -> forM_ logger $ \l -> loggerDiagnostic l sev code stage text,
            obRootSpan = root,
            obInterrupted = markInterrupted sc
          }
  r <- try (body ob)
  let code = case r of
        Right _ -> ExitSuccess
        Left ex -> fromMaybe (ExitFailure 1) (fromException ex)
  interrupted <- wasInterrupted sc
  -- The two are sent side by side, so that the end of the run waits
  -- for neither longer than its own bound.
  logsDone <- newEmptyMVar
  _ <- forkIO (maybe (pure Nothing) finishLogger logger >>= putMVar logsDone)
  traceWarning <- maybe (pure Nothing) (\t -> finishTracer t (exitInt code) interrupted) tracer
  logsWarning <- takeMVar logsDone
  mapM_ (writeErr . advisoryLine opts traceId) (catMaybes [traceWarning, logsWarning])
  when (obsSummary obs) $ do
    sm <- collectSummary sc subject modulePath code
    now <- getCurrentTime
    if optLogJson opts
      then writeErr (renderSummaryJson traceId now sm)
      else mapM_ writeErr (renderSummaryText sm)
  either (\ex -> throwIO (ex :: SomeException)) pure r
  where
    (subjectName, subjectAttr) = case subject of
      SubjectFunction f -> (f, ("lask.function", AStr f))
      SubjectCommand w -> (w, ("lask.command", AStr w))
    rootName = "lask " <> verb <> " " <> subjectName
    -- The context of 12.2 a line of @log@ has.
    contextAttrs = [("lask.module", AStr (T.pack modulePath)), subjectAttr]
    rootAttrs =
      [("lask.module", AStr (T.pack modulePath)), subjectAttr]
        <> [("lask.trace_id", AStr traceId) | otelTraceId traceId /= traceId]
    exitInt c = case c of
      ExitSuccess -> 0
      ExitFailure n -> n

-- | The advisory @W-OBS-EXPORT@ (spec 14.2) at run time.
advisoryLine :: CommonOpts -> TraceId -> Text -> Text
advisoryLine opts traceId message
  | optLogJson opts =
      TE.decodeUtf8 . BL.toStrict . A.encode . A.object $
        [ ("code", A.String code),
          ("severity", "warning"),
          ("stage", "runtime"),
          ("message", A.String message),
          ("traceId", A.String traceId)
        ]
  | otherwise = code <> ": " <> message
  where
    code = advisoryText WObsExport
