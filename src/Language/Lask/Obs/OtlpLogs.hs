{-# LANGUAGE OverloadedStrings #-}

-- | Log export over OTLP\/HTTP with JSON encoding (spec 12.11).
--
-- What a run writes on stderr as logs is sent as log records, each
-- with the trace and the span it belongs to (12.10), so that a viewer
-- can go from a span to its lines: the command execution log (12.3),
-- the lines of @log@ (15.12), and the diagnostics of the run's end.
-- Everything is masked before it reaches a sink (12.8), so what is
-- exported is what stderr would show.
--
-- Records are sent in batches, every few seconds or as soon as a batch
-- is full, and at the end of the run. A failure to send is a warning
-- and never changes the run; so is a collector too slow for the
-- output, whose records past a bound are dropped rather than held.
module Language.Lask.Obs.OtlpLogs
  ( -- * Records
    Severity (..),
    LogRecord (..),
    encodeLogsExport,
    -- * Logging a run
    Logger,
    newLogger,
    loggerCommandLog,
    loggerExecLog,
    loggerDiagnostic,
    finishLogger,
    -- * Bounds
    batchSize,
    pendingLimit,
  )
where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, tryPutMVar, takeMVar)
import Control.Monad (void, when)
import qualified Data.Aeson as A
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, getCurrentTime)
import Language.Lask.Obs.CommandLog (CommandLog (..), CommandLogKind (..), CommandLogSink)
import Language.Lask.Obs.Events (SpanId, TraceId)
import Language.Lask.Obs.Otlp (Attr (..), OtlpConfig (..), attrsJson, nanos, otelTraceId, postExport, resourceJson)
import Network.HTTP.Client (Manager, managerResponseTimeout, newManager, responseTimeoutMicro)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import System.Timeout (timeout)

-- Records -----------------------------------------------------------------------

-- | The levels of 12.2.
data Severity = SevInfo | SevWarn | SevError
  deriving (Show, Eq)

data LogRecord = LogRecord
  { lrTime :: UTCTime,
    lrSeverity :: Severity,
    lrBody :: Text,
    lrSpan :: SpanId,
    lrAttrs :: [(Text, Attr)]
  }
  deriving (Show, Eq)

-- | An @ExportLogsServiceRequest@ in the OTLP JSON encoding.
encodeLogsExport :: OtlpConfig -> Text -> Text -> [LogRecord] -> A.Value
encodeLogsExport cfg traceId version records =
  A.object
    [ ( "resourceLogs",
        A.toJSON
          [ A.object
              [ ("resource", resourceJson cfg),
                ( "scopeLogs",
                  A.toJSON
                    [ A.object
                        [ ("scope", A.object [("name", "lask"), ("version", A.String version)]),
                          ("logRecords", A.toJSON (map recordJson records))
                        ]
                    ]
                )
              ]
          ]
      )
    ]
  where
    recordJson r =
      A.object
        [ ("timeUnixNano", nanos (lrTime r)),
          ("observedTimeUnixNano", nanos (lrTime r)),
          ("severityNumber", A.Number (severityNumber (lrSeverity r))),
          ("severityText", A.String (severityText (lrSeverity r))),
          ("body", A.object [("stringValue", A.String (lrBody r))]),
          ("attributes", attrsJson (lrAttrs r)),
          ("traceId", A.String traceId),
          ("spanId", A.String (lrSpan r))
        ]
    severityNumber s = case s of
      SevInfo -> 9
      SevWarn -> 13
      SevError -> 17
    severityText s = case s of
      SevInfo -> "info"
      SevWarn -> "warn"
      SevError -> "error"

-- Logging a run ---------------------------------------------------------------

-- | Records sent in one request, and the number held unsent beyond
-- which records are dropped.
batchSize, pendingLimit :: Int
batchSize = 512
pendingLimit = 10000

data Logger = Logger
  { lgConfig :: OtlpConfig,
    lgManager :: Manager,
    lgTraceId :: Text,
    lgVersion :: Text,
    lgRoot :: SpanId,
    -- | Records not yet sent, newest first, with their number.
    lgPending :: IORef (Int, [LogRecord]),
    lgDropped :: IORef Int,
    -- | The span of each command execution still running, by its
    -- execution number: only its start line names it (12.3).
    lgSpans :: IORef (Map.Map Int SpanId),
    -- | The first failure to send, reported once at the end.
    lgFailure :: IORef (Maybe Text),
    -- | Filled when a batch is full, or to stop the sender.
    lgWake :: MVar (),
    lgStopping :: IORef Bool,
    -- | Filled once the sender has stopped.
    lgStopped :: MVar ()
  }

-- | Start logging a run, whose own span is the root: records are sent
-- every five seconds, or once a batch is full, until 'finishLogger'.
newLogger :: OtlpConfig -> TraceId -> Text -> SpanId -> IO Logger
newLogger cfg laskTraceId version root = do
  mgr <- newManager tlsManagerSettings {managerResponseTimeout = responseTimeoutMicro 5000000}
  lg <-
    Logger cfg mgr (otelTraceId laskTraceId) version root
      <$> newIORef (0, [])
      <*> newIORef 0
      <*> newIORef Map.empty
      <*> newIORef Nothing
      <*> newEmptyMVar
      <*> newIORef False
      <*> newEmptyMVar
  let loop = do
        _ <- timeout 5000000 (takeMVar (lgWake lg))
        stopping <- readIORef (lgStopping lg)
        if stopping
          then putMVar (lgStopped lg) ()
          else flush lg >> loop
  _ <- forkIO loop
  pure lg

-- | Pass every command log line on, sending it as a record of its
-- command's span.
loggerCommandLog :: Logger -> CommandLogSink -> CommandLogSink
loggerCommandLog lg sink cl = do
  case clKind cl of
    ClStart -> do
      let sid = fromMaybe (lgRoot lg) (clSpanId cl)
      atomicModifyIORef' (lgSpans lg) (\m -> (Map.insert (clExec cl) sid m, ()))
      record lg (LogRecord (clTimestamp cl) SevInfo ("$ " <> clCommand cl) sid (base <> [("lask.env", AStr (clEnvSummary cl)), ("lask.event", AStr "start")]))
    ClLine fd content -> do
      sid <- spanOf
      record lg (LogRecord (clTimestamp cl) SevInfo content sid (base <> [("log.iostream", AStr (if fd == 1 then "stdout" else "stderr"))]))
    ClExit code -> do
      sid <- ended
      record lg (LogRecord (clTimestamp cl) (if code == 0 then SevInfo else SevWarn) ("exit " <> T.pack (show code)) sid (base <> [("lask.event", AStr "exit"), ("process.exit.code", AInt code)]))
    ClKilled -> do
      sid <- ended
      record lg (LogRecord (clTimestamp cl) SevWarn "killed" sid (base <> [("lask.event", AStr "killed")]))
  sink cl
  where
    base = [("lask.exec", AInt (clExec cl))]
    spanOf = fromMaybe (lgRoot lg) . Map.lookup (clExec cl) <$> readIORef (lgSpans lg)
    ended = atomicModifyIORef' (lgSpans lg) $ \m ->
      (Map.delete (clExec cl) m, fromMaybe (lgRoot lg) (Map.lookup (clExec cl) m))

-- | A line of @log@ (15.12), already masked, from the call it was
-- written in, or the run's own span; with the context of 12.2.
loggerExecLog :: Logger -> [(Text, Attr)] -> Maybe SpanId -> Text -> IO ()
loggerExecLog lg context sid message = do
  now <- getCurrentTime
  record lg (LogRecord now SevInfo message (fromMaybe (lgRoot lg) sid) context)

-- | A diagnostic of the run's end, already masked: its code and stage
-- (14.3), and what stderr shows of it.
loggerDiagnostic :: Logger -> Severity -> Text -> Text -> Text -> IO ()
loggerDiagnostic lg severity code stage body = do
  now <- getCurrentTime
  record lg (LogRecord now severity body (lgRoot lg) [("lask.error.code", AStr code), ("lask.stage", AStr stage)])

record :: Logger -> LogRecord -> IO ()
record lg r = do
  held <- atomicModifyIORef' (lgPending lg) $ \(n, rs) ->
    if n >= pendingLimit then ((n, rs), Nothing) else ((n + 1, r : rs), Just (n + 1))
  case held of
    Nothing -> atomicModifyIORef' (lgDropped lg) (\d -> (d + 1, ()))
    Just n -> when (n `mod` batchSize == 0) (void (tryPutMVar (lgWake lg) ()))

-- | Send the records held, a batch at a time. A failure is kept for the
-- end, and the records are not sent again.
flush :: Logger -> IO ()
flush lg = do
  records <- atomicModifyIORef' (lgPending lg) (\(_, rs) -> ((0, []), reverse rs))
  mapM_ send (chunks records)
  where
    send batch = do
      r <- postExport (lgManager lg) (lgConfig lg) (encodeLogsExport (lgConfig lg) (lgTraceId lg) (lgVersion lg) batch)
      case r of
        Right () -> pure ()
        Left reason -> atomicModifyIORef' (lgFailure lg) (\f -> (Just (fromMaybe reason f), ()))
    chunks xs = case splitAt batchSize xs of
      ([], _) -> []
      (b, rest) -> b : chunks rest

-- | End the run's logs: everything held is sent, waiting at most five
-- seconds. The result is the warning to report, if records were not
-- sent.
finishLogger :: Logger -> IO (Maybe Text)
finishLogger lg = do
  finished <- timeout 5000000 $ do
    writeIORef (lgStopping lg) True
    void (tryPutMVar (lgWake lg) ())
    readMVar (lgStopped lg)
    flush lg
  failure <- readIORef (lgFailure lg)
  dropped <- readIORef (lgDropped lg)
  let url = ocEndpoint (lgConfig lg)
      droppedText =
        [ T.pack (show dropped) <> " log record" <> (if dropped == 1 then " was" else "s were") <> " dropped, the collector not keeping up with the output"
        | dropped > 0
        ]
      reasons = case (finished, failure) of
        (_, Just f) -> [f]
        (Nothing, _) -> ["timed out"]
        _ -> []
  pure $
    if null reasons && null droppedText
      then Nothing
      else Just ("could not send the logs to " <> url <> ": " <> T.intercalate "; " (reasons <> droppedText))

