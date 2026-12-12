{-# LANGUAGE OverloadedStrings #-}

-- | Environment resolution and command launching (spec 10, 12.3).
--
-- An 'EnvValue' is resolved to a concrete runtime configuration just
-- before command launch (10.4): @env@ entries substitute their
-- definition from the environment file; @docker@\/@local@ are used
-- directly. Commands run via the host shell, or in a container through
-- the container engine's client (10.10; "Language.Lask.Runtime.Container").
--
-- Child process stdout\/stderr are relayed line by line, in real
-- time, to the injected 'CommandLogSink' while also being captured
-- verbatim for the 'CommandResult' contract (spec 12.3: relaying must
-- not affect value semantics).
module Language.Lask.Runtime.Environment
  ( ResolvedEnv (..),
    resolveEnv,
    mkCommandRunner,
    mkCommandRunnerIn,
    mkFileRunner,
    mkSessionOpener,
    runLoggedProcess,
    runDeclaredCommand,
    envLogInfo,
  )
where

import Control.Concurrent.Async (concurrently)
import Control.Exception (IOException, bracket, finally, throwIO, try, uninterruptibleMask_)
import Control.Monad (forM, forM_, unless, void)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Set (Set)
import qualified Data.Set as Set
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Vector as V
import Language.Lask.Runtime.Glob (globPrefix, matchGlob)
import Language.Lask.Runtime.Image (ImagePins, Recipe (..), absentImage, imageExists, recipeSource, recipeTag, resolveRegistry)
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    listDirectory,
    makeAbsolute,
    pathIsSymbolicLink,
    removeFile,
  )
import System.FilePath (takeDirectory, (</>))
import System.IO.Error
  ( ioeGetErrorString,
    isAlreadyExistsError,
    isDoesNotExistError,
    isFullError,
    isPermissionError,
  )
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.IO as TIO
import Data.Time.Clock (getCurrentTime)
import Language.Lask.Builtins.Impl (CommandRunner, FileOp (..), FileRunner, SessionOpener)
import Language.Lask.Builtins.Shell (shellWords)
import Language.Lask.ErrorCode
import Language.Lask.Obs.CommandLog
import Language.Lask.Obs.Events (SpanId, newSpanId)
import Language.Lask.Access (AccessSet, EgressEntry)
import Language.Lask.Runtime.Container (BaseMount (..), ContainerBackend (..), ExecSpec (..), MountError (..), RunSpec (..), engineName, resolveBaseMounts, resolveVolumes, runArgs)
import Language.Lask.Runtime.Egress (Placement (..), denialMark, denialsSince, egressOf, placeEgress, placedOptions)
import Language.Lask.Runtime.Guard (Guard, guardHost, guardObserved, guardRun, observedAccess)
import Language.Lask.Runtime.ProcessStop
  ( newContainerName,
    stopGraceSeconds,
    stopProcessTree,
    withStoppableProcess,
  )
import Language.Lask.Runtime.Context (Runtime (..))
import Language.Lask.Runtime.Secrets (SecretRegistry, maskSecrets, maskSecretsJson)
import Language.Lask.Runtime.Shutdown (withForwardedSignals)
import Language.Lask.Runtime.Value
import Language.Lask.Serialize (valueToJson)
import System.Exit (ExitCode (..))
import System.IO (Handle, hClose, hGetLine, hIsTerminalDevice, stderr, stdin, stdout)
import System.Process
  ( CreateProcess (cwd, delegate_ctlc, std_err, std_in, std_out),
    ProcessHandle,
    StdStream (CreatePipe, Inherit),
    createProcess,
    getPid,
    proc,
    readCreateProcessWithExitCode,
    shell,
    waitForProcess,
  )

data ResolvedEnv
  = ResolvedLocal
  | -- | Image and remaining options.
    ResolvedDocker Text (Map Text Value)
  | -- | The recipe and the remaining options (spec 10.2 recipe form).
    ResolvedRecipe Recipe (Map Text Value)
  | -- | The container of a session (spec 15.5), and the environment it
    -- was started on.
    ResolvedSession Text ResolvedEnv
  deriving (Show, Eq)

-- | Resolve an environment value to a concrete configuration
-- (spec 10.4). The kinds are @local@ and @docker@; a @docker@ image is
-- either a registry reference or a recipe (10.2).
resolveEnv :: EnvValue -> Either LaskFailure ResolvedEnv
resolveEnv (EnvValue kind params) = case kind of
  "local" -> Right ResolvedLocal
  "docker" -> case (Map.lookup "image" params, Map.lookup "dockerfile" params) of
    (Just (VString img), _)
      | not (T.null img) -> Right (ResolvedDocker img (Map.delete "image" params))
    (_, Just (VString df))
      | not (T.null df) ->
          let ctx = case Map.lookup "context" params of
                Just (VString c) | not (T.null c) -> c
                _ -> T.pack (takeDirectory (T.unpack df))
              recipe = Recipe df ctx (recipeBuildArgs params) (platformOf params) (networkOf params)
              networkOf ps = case Map.lookup "build_network" ps of
                Just (VString t) -> Just t
                _ -> Nothing
           in Right (ResolvedRecipe recipe (foldr Map.delete params ["dockerfile", "context", "build_network"]))
    _ -> Left (ioFailure EIoEnvResolve "docker environment requires an image reference or a recipe")
  "session" -> case (Map.lookup "container" params, Map.lookup "origin" params) of
    (Just (VString name), Just (VEnv origin)) -> ResolvedSession name <$> resolveEnv origin
    _ -> Left (ioFailure EIoEnvResolve "internal: a container session without its container")
  other -> Left (ioFailure EIoEnvResolve ("unknown environment kind: '" <> other <> "'"))

-- | The build arguments a recipe environment declares (spec 10.2),
-- in name order. They are part of what the recipe hash covers (10.3),
-- so a changed argument is a different image.
recipeBuildArgs :: Map Text Value -> [(Text, Text)]
recipeBuildArgs opts = case Map.lookup "build_args" opts of
  Just (VMap m) -> [(k, t) | (k, VString t) <- Map.toAscList m]
  _ -> []

-- | The platform an environment names (spec 10.2). It is an image
-- option, which the recipe hash covers, and is also passed to @docker
-- run@, so the variant materialized is the one that runs.
platformOf :: Map Text Value -> Maybe Text
platformOf opts = case Map.lookup "platform" opts of
  Just (VString p) | not (T.null p) -> Just p
  _ -> Nothing

-- | The environment summary and 13.1 metadata JSON used by command
-- execution logs (spec 12.3). The summary follows environment
-- expression notation: @#local@, @#\<image\>@ for a registry
-- reference, and @#.\/\<path\>@ for a recipe.
--
-- A command in a session is logged with the environment the session
-- was started on: it is that environment's image that runs it.
envLogInfo :: EnvValue -> ResolvedEnv -> (Text, A.Value)
envLogInfo ev (ResolvedSession _ origin) = envLogInfo ev origin
envLogInfo _ resolved = (summary, json)
  where
    -- Sessions are taken by the equation above.
    summary = case resolved of
      ResolvedLocal -> "#local"
      ResolvedDocker img _ -> "#" <> img
      ResolvedRecipe r _ -> "#" <> recipeSource (rcDockerfile r)
    resolvedEnvValue = case resolved of
      ResolvedLocal -> EnvValue "local" Map.empty
      ResolvedDocker img opts -> EnvValue "docker" (Map.insert "image" (VString img) opts)
      ResolvedRecipe r opts -> EnvValue "docker" (Map.insert "dockerfile" (VString (rcDockerfile r)) opts)
    json = valueToJson (VEnv resolvedEnvValue)

-- | Run one declared command with its argument vector (spec 11.8).
--
-- Unlike a command execution expression this creates no shell, so an
-- argument containing whitespace cannot be re-split.
--
-- The program's stdout is always Lask's stdout, so @lask cmd@ can be
-- piped like the program it runs (spec 11.3: its stdout belongs to the
-- program). What varies is stderr. When all three standard streams are
-- terminals it is attached directly, because a prefixed line-buffered
-- relay cannot carry a prompt, a pager, or a progress display, and
-- interactivity takes precedence over the relay; otherwise it is
-- relayed as the command execution log (12.3). The start and exit
-- lines are written either way.
runDeclaredCommand ::
  Runtime ->
  ContainerBackend ->
  ImagePins ->
  FilePath ->
  CommandLogSink ->
  -- | Force the relay even on a terminal (@--log-format json@).
  Bool ->
  -- | The access constraints that cover the command (spec 10.11).
  Guard ->
  EnvValue ->
  -- | Program name (the declared command word).
  Text ->
  -- | Its arguments, each preserved as one word.
  [Text] ->
  IO (Either LaskFailure Int)
runDeclaredCommand rt backend pins baseDir0 sink forceRelay guard envValue prog argv = do
  baseDir <- makeAbsolute baseDir0
  tty <- allTerminals
  let interactive = tty && not forceRelay
  case resolveEnv envValue of
    Left failure -> pure (Left failure)
    Right resolved -> do
      let (sm, ej) = envLogInfo envValue resolved
          rendered = shellWords (prog : argv)
          launch cp = launchWith (pure (cp, pure ()))
          launchWith acquire = do
            r <- try (bracket acquire snd (runAttachedProcess (runtimeSecrets rt) sink sm ej rendered interactive . fst))
            pure (mapLaunchFailure r)
      case resolved of
        ResolvedLocal -> do
          guardHost guard
          launch ((proc (T.unpack prog) (map T.unpack argv)) {cwd = Just baseDir})
        _ -> do
          img <- materializedImage backend pins baseDir resolved
          case img of
            Left failure -> pure (Left failure)
            Right Nothing -> pure (Left (ioFailure EIoEnvResolve "internal: a container environment resolved to the host"))
            -- No shell is created, so the program name becomes the
            -- entrypoint and the remaining words are passed as they
            -- stand. Stdin is always attached, since the program's
            -- stdin is that of @lask cmd@ whether or not it is a
            -- terminal; a terminal is allocated only when all three
            -- streams are one.
            Right (Just (image, opts, mounts, placed)) ->
              withDenials (runtimeSecrets rt) sink sm ej 1 rendered (fst <$> placed) $
                launchWith
                  . guardedRun
                    backend
                    guard
                    placed
                  $ RunSpec
                    { runBaseDir = baseDir,
                      runName = Nothing,
                      runImage = image,
                      runOptions = opts,
                      runStdin = True,
                      runTty = interactive,
                      runEntrypoint = prog,
                      runCommand = argv,
                      runMounts = mounts
                    }
  where
    allTerminals =
      and <$> mapM hIsTerminalDevice [stdin, stdout, stderr]
    mapLaunchFailure r = case r of
      Left e -> Left (ioFailure EIoEnvResolve ("cannot launch command: " <> T.pack (show (e :: IOException))))
      Right code -> Right code

-- | Run a process with the caller's stdin and stdout attached,
-- emitting the start and exit lines of the command execution log. When
-- not interactive, stderr is relayed line by line as @2|@ entries
-- instead of being attached (spec 11.8).
runAttachedProcess ::
  SecretRegistry ->
  CommandLogSink ->
  Text ->
  A.Value ->
  Text ->
  -- | Attach stderr directly rather than relaying it.
  Bool ->
  CreateProcess ->
  IO Int
runAttachedProcess reg sink summary envJson0 rendered interactive cp = do
  maskedCmd <- maskSecrets reg rendered
  emit maskedCmd ClStart
  (_, _, mErr, ph) <-
    createProcess
      cp
        { std_in = Inherit,
          std_out = Inherit,
          std_err = if interactive then Inherit else CreatePipe,
          delegate_ctlc = True
        }
  -- SIGTERM goes to the program, as INT does from the terminal
  -- (spec 11.8), for as long as it runs: lask waits for it to act on
  -- it. The relay of its stderr lasts until it exits, so it is covered
  -- too.
  pid <- getPid ph
  exitCode <- withForwardedSignals pid $ do
    mapM_ (relayErr maskedCmd) mErr
    waitForProcess ph
  let code = case exitCode of
        ExitSuccess -> 0
        ExitFailure n -> n
  emit maskedCmd (ClExit code)
  pure code
  where
    emit maskedCmd kind = do
      now <- getCurrentTime
      envJson <- maskSecretsJson reg envJson0
      sink (CommandLog now summary envJson 1 maskedCmd kind Nothing Nothing)

    relayErr maskedCmd h = go ""
      where
        go pending = do
          chunkT <- TIO.hGetChunk h
          if T.null chunkT
            then unless (T.null pending) (emitLine maskedCmd pending)
            else do
              let (ls, rest) = splitLines (pending <> chunkT)
              mapM_ (emitLine maskedCmd) ls
              go rest
    emitLine maskedCmd l = do
      now <- getCurrentTime
      masked <- maskSecrets reg l
      envJson <- maskSecretsJson reg envJson0
      sink (CommandLog now summary envJson 1 maskedCmd (ClLine 2 masked) Nothing Nothing)
    splitLines t = case T.breakOn "\n" t of
      (_, rest) | T.null rest -> ([], t)
      (l, rest) -> let (ls, r) = splitLines (T.drop 1 rest) in (T.stripEnd l : ls, r)

-- | Real command runner over the three environment families
-- (spec 10.2, 10.8): a unified result contract regardless of the
-- environment, with infrastructure failures mapped to external I\/O
-- errors, and child output relayed to the command execution log
-- (spec 12.3). Allocated in IO: it carries the execution-number
-- counter, unique within the top-level execution even across
-- concurrent commands (12.3).
mkCommandRunner :: Runtime -> ContainerBackend -> ImagePins -> FilePath -> CommandLogSink -> IO CommandRunner
mkCommandRunner rt backend pins baseDir sink = ($ Nothing) <$> mkCommandRunnerIn rt backend pins baseDir sink

-- | A runner for each span commands are run in (spec 12.10): every
-- execution gets a span of its own, whose parent is the one given, and
-- its log lines carry both. The execution numbers are shared by all.
mkCommandRunnerIn :: Runtime -> ContainerBackend -> ImagePins -> FilePath -> CommandLogSink -> IO (Maybe SpanId -> CommandRunner)
mkCommandRunnerIn rt backend pins baseDir0 sink0 = do
  -- The base directory is mounted into containers (spec 10.5), and a
  -- bind mount requires an absolute path.
  baseDir <- makeAbsolute baseDir0
  counter <- newIORef 0
  pure $ \parent guard envValue cmd -> do
    spanId <- newSpanId
    let sink cl = sink0 cl {clSpanId = Just spanId, clParentSpanId = parent}
    case resolveEnv envValue of
      Left failure -> pure (Left failure)
      Right resolved -> do
        execNo <- atomicModifyIORef' counter (\n -> (n + 1, n + 1))
        let (summary, envJson) = envLogInfo envValue resolved
            run' fed stopC acquire engineFailure = do
              r <- try (bracket acquire snd (\(cp, _) -> runLoggedProcess rt sink summary envJson execNo cmd fed stopC cp))
              pure $ case r of
                Left e ->
                  Left (ioFailure EIoEnvResolve ("cannot launch command: " <> T.pack (show (e :: IOException))))
                Right (code, out, errOut)
                  | Just msg <- engineFailure code errOut -> Left (ioFailure EIoEnvResolve msg)
                  | otherwise -> Right (code, out, errOut)
        img <- case resolved of
          ResolvedSession _ _ -> pure (Right Nothing)
          _ -> materializedImage backend pins baseDir resolved
        case img of
          Left failure -> pure (Left failure)
          Right Nothing
            | ResolvedSession name _ <- resolved -> do
                guardSession guard name
                inSession name $ \marker ->
                  -- No exit code is the engine's own here: the
                  -- session's container is known to be running, and
                  -- one that stops under the command ends the session.
                  run'
                    (Just cmd)
                    (stopSessionCommand backend name marker)
                    (pure (cbExecProcess backend (sessionExecFed name marker), pure ()))
                    (\_ _ -> Nothing)
          Right Nothing -> do
            guardHost guard
            run' Nothing (pure ()) (pure ((shell (T.unpack cmd)) {cwd = Just baseDir}, pure ())) (\_ _ -> Nothing)
          Right (Just (image, opts, mounts, placed)) -> do
            name <- newContainerName
            withDenials (runtimeSecrets rt) sink summary envJson execNo cmd (fst <$> placed) $
              run' (Just cmd) (cbStop backend stopGraceSeconds name) (guardedRun backend guard placed (shellRunFed baseDir name image opts mounts)) (cbRunFailure backend)

-- Container sessions (spec 15.5) -------------------------------------------

-- | The containers of the sessions whose body has not returned. A
-- session value can outlive its body — returned from it, or held by a
-- computation it started — and a command run with it then is told
-- apart from one whose container stopped on its own.
openSessions :: IORef (Set Text)
openSessions = unsafePerformIO (newIORef Set.empty)
{-# NOINLINE openSessions #-}

-- | What the container of each open session was given, as the guard
-- read it when the container was started (spec 10.11): a command run
-- in the session reaches what the container does.
sessionAccess :: IORef (Map Text (Either Text AccessSet))
sessionAccess = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE sessionAccess #-}

-- | Hold a command run in a session to the constraints that cover it,
-- by what the session's container was given.
guardSession :: Guard -> Text -> IO ()
guardSession g name = do
  known <- Map.lookup name <$> readIORef sessionAccess
  mapM_ (guardObserved g) known

-- | The client process of a container run, once the guard has held
-- what the client is given to the constraints that cover the use (spec
-- 10.11).
guardedRun :: ContainerBackend -> Guard -> Maybe (Placement, [EgressEntry]) -> RunSpec -> IO (CreateProcess, IO ())
guardedRun backend g placed spec = do
  guardRun g (runBaseDir spec) (egressOf' placed) (absentPaths spec) (runArgs (cbEngine backend) spec)
  cbRunProcess backend spec

-- | The paths given @"none"@ that the host does not have, which are
-- not mounted (spec 10.2).
absentPaths :: RunSpec -> [Text]
absentPaths spec = [k | BaseAbsent k <- runMounts spec]

-- | The network a container placed with an egress proxy is on, and the
-- entries it lists (spec 10.12).
egressOf' :: Maybe (Placement, [EgressEntry]) -> Maybe (Text, [EgressEntry])
egressOf' = fmap (\(p, es) -> (plInside p, es))

-- | Run a command in a session's container, if the session is open;
-- it fails as closed if the session ends while the command runs, since
-- its container went with it. The action is given the marker the
-- command's processes carry, by which they are stopped (8.7).
inSession :: Text -> (Text -> IO (Either LaskFailure a)) -> IO (Either LaskFailure a)
inSession name act = do
  open <- Set.member name <$> readIORef openSessions
  if not open
    then pure (Left sessionClosed)
    else do
      marker <- newContainerName
      r <- act marker
      still <- Set.member name <$> readIORef openSessions
      pure (if still then r else Left sessionClosed)

sessionClosed :: LaskFailure
sessionClosed =
  runtimeFailure ERuntimeSessionClosed $
    "the container of this with_container has been removed: its body has returned, "
      <> "so a command cannot run in it any more"

-- | A command string run through @/bin/sh@ in a session's container,
-- its processes marked as this command's (see 'stopSessionCommand').
sessionExec :: Text -> Bool -> Text -> Text -> ExecSpec
sessionExec name wantStdin marker cmd =
  ExecSpec
    { execContainer = name,
      execStdin = wantStdin,
      execUser = Nothing,
      execEnv = [(sessionMarkerVar, marker)],
      execCommand = ["/bin/sh", "-c", cmd]
    }

-- | A command run in a session as 'commandFromStdin' runs it.
sessionExecFed :: Text -> Text -> ExecSpec
sessionExecFed name marker =
  (sessionExec name True marker "") {execCommand = "/bin/sh" : commandFromStdin}

-- | The arguments of a @/bin/sh@ that reads its command string from its
-- standard input, to the end, and runs it with that input empty, as a
-- command's is (spec 10.2). The command string is thereby on no command
-- line: neither the engine client's on the host nor the shell's in the
-- container, both of which the host's process list shows. Only the
-- shell's builtins read it, so an image needs nothing beyond @/bin/sh@.
commandFromStdin :: [Text]
commandFromStdin =
  [ "-c",
    T.intercalate
      "\n"
      [ "lask_command=",
        "while IFS= read -r lask_line || [ -n \"$lask_line\" ]; do lask_command=\"$lask_command$lask_line",
        "\"; done",
        "unset lask_line",
        "exec </dev/null",
        "eval \"$lask_command\""
      ]
  ]

-- | The variable that marks the processes of one command in a
-- session. A process inherits it from the one that started it, so it
-- finds every process of the command, where the process tree of the
-- client on the host reaches none of them.
sessionMarkerVar :: Text
sessionMarkerVar = "LASK_SESSION_EXEC"

-- | Stop an abandoned command in a session (spec 8.7): a termination
-- request to every process that carries its marker, then, for those
-- still there after the grace period, a kill. The container is the
-- session's and stays. Run as root, which can read the environment of
-- every process whatever user the session runs as.
stopSessionCommand :: ContainerBackend -> Text -> Text -> IO ()
stopSessionCommand backend name marker =
  void . (try :: IO a -> IO (Either IOException a)) $
    readCreateProcessWithExitCode
      ( cbExecProcess
          backend
          ExecSpec
            { execContainer = name,
              execStdin = False,
              execUser = Just "0",
              execEnv = [],
              execCommand = ["/bin/sh", "-c", script, "sh", sessionMarkerVar <> "=" <> marker, T.pack (show stopGraceSeconds)]
            }
      )
      ""
  where
    -- An environment is read whole, its NUL separators dropped, so a
    -- marker is matched as a substring; markers are all one length,
    -- so none is found inside another.
    script =
      T.unlines
        [ "procs() { for d in /proc/[0-9]*; do case \"$(cat \"$d/environ\")\" in *\"$1\"*) printf '%s ' \"${d#/proc/}\";; esac; done; }",
          "p=$(procs \"$1\" 2>/dev/null); [ -n \"$p\" ] || exit 0",
          "kill -TERM $p 2>/dev/null",
          "i=0",
          "while [ \"$i\" -lt \"$2\" ]; do sleep 1; p=$(procs \"$1\" 2>/dev/null); [ -n \"$p\" ] || exit 0; i=$((i + 1)); done",
          "kill -KILL $p 2>/dev/null",
          "exit 0"
        ]

-- | The line the process a session's container runs writes once it
-- has started.
sessionReady :: Text
sessionReady = "lask-session-ready"

-- | Open container sessions for @with_container@ (spec 15.5).
--
-- The container runs a shell that reads its stdin until the end, and
-- lask holds the other end. Closing it ends the container, which is
-- removed then (@--rm@); and so does lask's exit, however it exits, so
-- a session never outlives the run that opened it.
mkSessionOpener :: ContainerBackend -> ImagePins -> FilePath -> IO SessionOpener
mkSessionOpener backend pins baseDir0 = do
  baseDir <- makeAbsolute baseDir0
  pure $ \guard say envValue body -> case resolveEnv envValue of
    Left failure -> throwIO failure
    -- The host keeps its state already, and a session is already one.
    Right ResolvedLocal -> body envValue
    Right (ResolvedSession _ _) -> body envValue
    Right resolved -> do
      img <- materializedImage backend pins baseDir resolved
      case img of
        Left failure -> throwIO failure
        Right Nothing -> body envValue
        Right (Just (image, opts, mounts, placed)) -> do
          name <- newContainerName
          let (summary, _) = envLogInfo envValue resolved
              spec = shellRun baseDir name image opts mounts True ("echo " <> sessionReady <> "; while read -r _; do :; done")
              -- What the container is given, which each command run
              -- in it is held to as well (spec 10.11).
              observed = observedAccess baseDir (egressOf' placed) (absentPaths spec) (runArgs (cbEngine backend) spec)
          guardObserved guard observed
          acquired <- try (cbRunProcess backend spec)
          (cp, cleanup) <- case acquired of
            Left e -> throwIO (ioFailure EIoEnvResolve ("cannot launch " <> engineName (cbEngine backend) <> ": " <> T.pack (show (e :: IOException))))
            Right x -> pure x
          -- The client has read its file of variables once the
          -- container is up, so the file goes then, not with the session.
          flip finally cleanup . bracket (start cp name observed) (close say name) $ \p -> do
            awaitReady p
            cleanup
            say ("container " <> name <> " started on " <> summary <> " for with_container")
            body (EnvValue "session" (Map.fromList [("container", VString name), ("origin", VEnv envValue)]))
  where
    start cp name observed = do
      r <- try (createProcess cp {std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe})
      case r of
        Left e -> throwIO (ioFailure EIoEnvResolve ("cannot launch " <> engineName (cbEngine backend) <> ": " <> T.pack (show (e :: IOException))))
        Right p -> do
          atomicModifyIORef' openSessions (\ss -> (Set.insert name ss, ()))
          atomicModifyIORef' sessionAccess (\m -> (Map.insert name observed m, ()))
          pure p

    -- The ready line, or the reason the container did not start.
    awaitReady (_, Just out, Just err, ph) = do
      line <- try (hGetLine out) :: IO (Either IOException String)
      case line of
        Right l | T.strip (T.pack l) == sessionReady -> pure ()
        _ -> do
          code <- waitForProcess ph
          errText <- TE.decodeUtf8With TEE.lenientDecode <$> BS.hGetContents err
          let n = case code of
                ExitSuccess -> 0
                ExitFailure c -> c
          throwIO . ioFailure EIoEnvResolve $
            maybe ("the container of with_container did not start: " <> T.strip errText) id (cbRunFailure backend n errText)
    awaitReady _ = pure ()

    -- Closed before the container is removed, so a command it stops
    -- fails as closed rather than with the exit code the removal gave
    -- it. Not interrupted: a second cancellation must not leave the
    -- container behind.
    close say name (mIn, mOut, mErr, ph) = uninterruptibleMask_ $ do
      atomicModifyIORef' openSessions (\ss -> (Set.delete name ss, ()))
      atomicModifyIORef' sessionAccess (\m -> (Map.delete name m, ()))
      mapM_ closeQuietly mIn
      cbStop backend 0 name
      stopProcessTree stopGraceSeconds ph
      mapM_ (mapM_ closeQuietly) [mOut, mErr]
      say ("container " <> name <> " of with_container removed")

    closeQuietly h = void (try (hClose h) :: IO (Either IOException ()))

-- | Run a command in a container placed with an egress proxy, and log
-- each destination the proxy refused while it ran as a line of the
-- command (spec 10.12, 12.3), whether it succeeded or not.
withDenials :: SecretRegistry -> CommandLogSink -> Text -> A.Value -> Int -> Text -> Maybe Placement -> IO a -> IO a
withDenials _ _ _ _ _ _ Nothing act = act
withDenials reg sink summary envJson execNo cmd (Just p) act = do
  mark <- denialMark p
  r <- act
  denied <- denialsSince p mark
  unless (null denied) $ do
    maskedCmd <- maskSecrets reg cmd
    envJson' <- maskSecretsJson reg envJson
    mapM_
      ( \d -> do
          now <- getCurrentTime
          sink (CommandLog now summary envJson' execNo maskedCmd (ClLine 2 ("egress denied: " <> d)) Nothing Nothing)
      )
      denied
  pure r

-- | A container run of a command string that @/bin/sh@ reads from its
-- standard input ('commandFromStdin'), named so that it can be stopped
-- if the command is abandoned (8.7).
shellRunFed :: FilePath -> Text -> Text -> Map Text Value -> [BaseMount] -> RunSpec
shellRunFed baseDir name image opts mounts =
  (shellRun baseDir name image opts mounts True "") {runCommand = commandFromStdin}

-- | A container run of a command string through @/bin/sh@, named so
-- that it can be stopped if the command is abandoned (8.7); with stdin
-- kept open when the shell is to be fed on it (the filesystem runner
-- writes a file that way, so no file content has to fit on a command
-- line).
shellRun :: FilePath -> Text -> Text -> Map Text Value -> [BaseMount] -> Bool -> Text -> RunSpec
shellRun baseDir name image opts mounts wantStdin cmd =
  RunSpec
    { runBaseDir = baseDir,
      runName = Just name,
      runImage = image,
      runOptions = opts,
      runStdin = wantStdin,
      runTty = False,
      runEntrypoint = "/bin/sh",
      runCommand = ["-c", cmd],
      runMounts = mounts
    }

-- | The image a resolved environment runs in, or 'Nothing' for the
-- local one (spec 10.4). A registry reference resolves to the image the
-- lock pins it to, a recipe to its content-addressed tag. Neither is
-- pulled or built here (10.3): an image that is not on the daemon is a
-- failure that names the command that materializes it.
--
-- The mounts of the base directory its run options ask for come with
-- it (10.2): a value no option takes is @E-RUNTIME-VALUE@, and a path
-- the host does not have, or that leads out of the base directory,
-- keeps the command from running (@E-IO-ENV-RESOLVE@).
materializedImage ::
  ContainerBackend ->
  ImagePins ->
  FilePath ->
  ResolvedEnv ->
  IO (Either LaskFailure (Maybe (Text, Map Text Value, [BaseMount], Maybe (Placement, [EgressEntry]))))
materializedImage backend pins baseDir resolved = do
  img <- imageOf
  case img of
    Right (Just (image, written)) -> do
      mounts <- resolveVolumes baseDir written >>= either (pure . Left) (\opts -> fmap (\ms -> (opts, ms)) <$> resolveBaseMounts baseDir opts)
      case mounts of
        Right (opts, ms) -> do
          -- A container given egress is placed beside its proxy
          -- (spec 10.12), which is made the first time it is needed.
          placed <- case egressOf opts of
            Left failure -> pure (Left failure)
            Right Nothing -> pure (Right (opts, Nothing))
            Right (Just es) -> fmap (\p -> (placedOptions p opts, Just (p, es))) <$> placeEgress backend es
          pure (fmap (\(opts', p) -> Just (image, opts', ms, p)) placed)
        Left (MountInvalid e) -> pure (Left (runtimeFailure ERuntimeValue e))
        Left (MountUnresolved e) -> pure (Left (ioFailure EIoEnvResolve e))
    Right Nothing -> pure (Right Nothing)
    Left failure -> pure (Left failure)
  where
    imageOf = case resolved of
      ResolvedLocal -> pure (Right Nothing)
      ResolvedSession _ _ -> pure (Left (ioFailure EIoEnvResolve "internal: a container session has no image of its own"))
      ResolvedDocker ref opts -> fmap (\image -> Just (image, opts)) <$> resolveRegistry backend pins ref
      ResolvedRecipe r opts -> do
        let df = rcDockerfile r
        tagE <- recipeTag baseDir r
        case tagE of
          Left e -> pure (Left (ioFailure EIoImageMissing e))
          Right tag -> do
            ok <- imageExists backend tag
            if not ok
              then
                Left
                  <$> absentImage backend ("image for recipe '" <> df <> "' is not materialized; run 'lask sync'")
              else pure (Right (Just (tag, opts)))

-- | Run a process, relaying its output line by line to the command
-- execution log (spec 12.3) while capturing both streams verbatim.
-- Always emits the @start@ log entry, then @exit \<code\>@, or
-- @killed@ when the run is abandoned before the process exits and the
-- process is stopped (8.7).
runLoggedProcess ::
  Runtime ->
  CommandLogSink ->
  -- | Environment summary for log lines.
  Text ->
  -- | Environment metadata JSON (13.1).
  A.Value ->
  -- | Execution number (spec 12.3).
  Int ->
  -- | Command string (rendered on the start line).
  Text ->
  -- | What the process is given on its standard input, which then
  -- ends; nothing when it is 'Nothing'.
  Maybe Text ->
  -- | Stop the container the process runs, if it runs one.
  IO () ->
  CreateProcess ->
  IO (Int, Text, Text)
runLoggedProcess rt sink summary envJson0 execNo cmd fed stopC cp = do
  -- Masked against the registry as it stands now (spec 12.8), before
  -- the command runs and before any sink can retain the log record.
  maskedCmd <- maskSecrets reg cmd
  let stop ph = do
        -- A process already reaped exited on its own, and its exit
        -- line may already be written.
        running <- getPid ph
        stopProcess stopC ph
        mapM_ (const (emit maskedCmd ClKilled)) running
  withStoppableProcess
    cp {std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
    stop
    $ \(mIn, mOut, mErr, ph) -> do
      -- A shell that reads its command from stdin stops reading at the
      -- end of it; one that has exited already leaves a broken pipe,
      -- which its exit code reports.
      forM_ mIn $ \h -> do
        forM_ fed $ \t -> void (try (BS.hPut h (TE.encodeUtf8 t)) :: IO (Either IOException ()))
        void (try (hClose h) :: IO (Either IOException ()))
      emit maskedCmd ClStart
      (out, errOut) <- case (mOut, mErr) of
        (Just hOut, Just hErr) ->
          concurrently (relayStream maskedCmd 1 hOut) (relayStream maskedCmd 2 hErr)
        _ -> pure ("", "")
      exitCode <- waitForProcess ph
      let code = case exitCode of
            ExitSuccess -> 0
            ExitFailure n -> n
      emit maskedCmd (ClExit code)
      pure (code, out, errOut)
  where
    reg = runtimeSecrets rt

    -- `cmd` (unmasked) already drove `cp` before this function was
    -- even called, so passing the masked copy here only affects what
    -- gets logged, never execution.
    emit maskedCmd kind = do
      now <- getCurrentTime
      envJson <- maskSecretsJson reg envJson0
      sink (CommandLog now summary envJson execNo maskedCmd kind Nothing Nothing)

    -- Read a stream in chunks: accumulate the raw text verbatim for
    -- the CommandResult (trailing newlines and unterminated final
    -- lines preserved; never masked — the language must see the real
    -- value, spec 8.7), and relay completed lines as they arrive
    -- (masked, since only the log copy is observation data).
    relayStream :: Text -> Int -> Handle -> IO Text
    relayStream maskedCmd fd h = go [] ""
      where
        go rawAcc pending = do
          chunk <- TIO.hGetChunk h
          if T.null chunk
            then do
              unless (T.null pending) (relayLine pending)
              hClose h
              pure (T.concat (reverse rawAcc))
            else do
              let combined = pending <> chunk
                  pieces = T.splitOn "\n" combined
                  completeLines = init pieces
                  pending' = last pieces
              mapM_ relayLine completeLines
              go (chunk : rawAcc) pending'
        relayLine line = maskSecrets reg (stripCR line) >>= emit maskedCmd . ClLine fd
        stripCR = T.dropWhileEnd (== '\r')

-- | Build the filesystem runner behind the built-ins of spec 15.11.
--
-- Every operation acts on the filesystem of the environment it is
-- given: the host for @local@, and the container's own filesystem for
-- a container environment, where the base directory is mounted at
-- @\/work@ exactly as it is for commands (10.5). No path reaches a
-- filesystem the program did not name.
--
-- No command execution log is emitted (15.11): nothing here is a
-- command execution expression, and a read is not something the user
-- wrote a command for.
mkFileRunner :: ContainerBackend -> ImagePins -> FilePath -> IO FileRunner
mkFileRunner backend pins baseDir0 = do
  baseDir <- makeAbsolute baseDir0
  pure $ \guard envValue op ->
    case resolveEnv envValue of
      Left failure -> pure (Left failure)
      Right resolved -> do
        img <- case resolved of
          ResolvedSession _ _ -> pure (Right Nothing)
          _ -> materializedImage backend pins baseDir resolved
        -- The environment belongs in the diagnostic (spec 15.11): a
        -- path that is absent in a container is often present on the
        -- host, and the message has to say which filesystem was read.
        let (summary, _) = envLogInfo envValue resolved
        case img of
          Left failure -> pure (Left failure)
          Right Nothing
            | ResolvedSession name _ <- resolved -> do
                guardSession guard name
                inSession name $ \marker ->
                  let launch wantStdin cmd =
                        pure
                          ( cbExecProcess backend (sessionExec name wantStdin marker cmd),
                            pure (),
                            stopSessionCommand backend name marker,
                            \_ _ -> Nothing
                          )
                   in containerFileOp backend summary launch op
          Right Nothing -> guardHost guard >> localFileOp summary baseDir op
          Right (Just (image, opts, mounts, placed)) ->
            let launch wantStdin cmd = do
                  name <- newContainerName
                  (cp, cleanup) <- guardedRun backend guard placed (shellRun baseDir name image opts mounts wantStdin cmd)
                  pure (cp, cleanup, cbStop backend stopGraceSeconds name, cbRunFailure backend)
             in containerFileOp backend summary launch op

-- | Resolve a path written by the program against the base directory
-- (spec 10.5). An absolute path is taken as it stands.
localPath :: FilePath -> Text -> FilePath
localPath baseDir p
  | T.isPrefixOf "/" p = T.unpack p
  | otherwise = baseDir </> T.unpack p

-- | Perform an operation on the host filesystem.
localFileOp :: Text -> FilePath -> FileOp -> IO (Either LaskFailure Value)
localFileOp summary baseDir op = case op of
  FileRead p -> guarded p $ \fp -> do
    bs <- BS.readFile fp
    pure $ case TE.decodeUtf8' bs of
      Left _ -> Left (ioFailure EIoDataDecode (notUtf8 summary p))
      Right t -> Right (VString t)
  FileWrite p contents -> guarded p $ \fp -> do
    BS.writeFile fp (TE.encodeUtf8 contents)
    pure (Right VVoid)
  -- A missing component is false, not a failure (spec 15.11).
  FileExists p -> do
    let fp = localPath baseDir p
    isFile <- doesFileExist fp
    isDir <- doesDirectoryExist fp
    pure (Right (VBool (isFile || isDir)))
  FileRemove p -> guarded p $ \fp -> do
    isFile <- doesFileExist fp
    if isFile
      then removeFile fp >> pure (Right VVoid)
      else do
        isDir <- doesDirectoryExist fp
        pure $
          if isDir
            then Left (fsFailure summary p "path is a directory")
            else -- Removing what is not there succeeds (spec 15.11),
            -- so a cleanup path needs no prior test.
              Right VVoid
  FileMakeDir p -> guarded p $ \fp -> do
    createDirectoryIfMissing True fp
    pure (Right VVoid)
  FileListDir p -> guarded p $ \fp -> do
    isDir <- doesDirectoryExist fp
    if not isDir
      then pure (Left (fsFailure summary p "not a directory"))
      else do
        entries <- listDirectory fp
        pure (Right (textArray (sort (map T.pack entries))))
  FileGlob pat -> do
    let root = localPath baseDir (globRoot pat)
    isDir <- doesDirectoryExist root
    if not isDir
      then -- A pattern rooted at a directory that does not exist
      -- matches nothing; that is not a failure (spec 15.11).
        pure (Right (textArray []))
      else do
        r <- try (walkTree root)
        pure $ case r of
          Left e -> Left (fsFailure summary pat (ioMessage e))
          Right rels -> Right (globResult pat rels)
  where
    guarded p act = do
      r <- try (act (localPath baseDir p))
      pure $ case r of
        Left e -> Left (fsFailure summary p (ioMessage e))
        Right v -> v

-- | Every path under a root, relative to it, directories included.
-- A symbolic link is reported but never descended into, so a link
-- cycle cannot make the traversal diverge.
walkTree :: FilePath -> IO [Text]
walkTree root = go ""
  where
    go rel = do
      let dir = if T.null rel then root else root </> T.unpack rel
      entries <- listDirectory dir
      fmap concat . forM (sort entries) $ \e -> do
        let child = if T.null rel then T.pack e else rel <> "/" <> T.pack e
            fp = dir </> e
        isDir <- doesDirectoryExist fp
        link <- pathIsSymbolicLink fp
        rest <- if isDir && not link then go child else pure []
        pure (child : rest)

-- | Perform an operation inside a container, through one short shell
-- command. The base directory is mounted at @\/work@ and is the
-- working directory, so a relative path means the same thing it does
-- for a command in the same environment (spec 10.5).
containerFileOp ::
  ContainerBackend ->
  Text ->
  -- | The process that runs a command string, given whether it is fed
  -- on stdin; what to do once it has exited; how to stop it; and which
  -- of its exits are the engine's.
  (Bool -> Text -> IO (CreateProcess, IO (), IO (), Int -> Text -> Maybe Text)) ->
  FileOp ->
  IO (Either LaskFailure Value)
containerFileOp backend summary launch op = case op of
  FileRead p ->
    interpret p (shCmd ["cat", "--", shQuote p]) Nothing $ \_ out ->
      case TE.decodeUtf8' out of
        Left _ -> Left (ioFailure EIoDataDecode (notUtf8 summary p))
        Right t -> Right (VString t)
  -- The content travels on stdin, so no file has to fit on a command
  -- line and no quoting of the content is involved.
  FileWrite p contents ->
    interpret p (shCmd ["cat", ">", shQuote p]) (Just contents) $ \_ _ ->
      Right VVoid
  FileExists p ->
    run (shCmd ["test", "-e", shQuote p]) Nothing >>= \r -> pure $ case r of
      Left failure -> Left failure
      Right (code, _, _) -> Right (VBool (code == 0))
  FileRemove p ->
    interpret p (shCmd ["rm", "-f", "--", shQuote p]) Nothing $ \_ _ -> Right VVoid
  FileMakeDir p ->
    interpret p (shCmd ["mkdir", "-p", "--", shQuote p]) Nothing $ \_ _ -> Right VVoid
  FileListDir p ->
    let q = shQuote p
        cmd = "if [ -d " <> q <> " ]; then ls -A -- " <> q <> "; else exit 2; fi"
     in interpret p cmd Nothing $ \_ out ->
          Right (textArray (sort (lines' out)))
  FileGlob pat ->
    let root = globRoot pat
        q = shQuote (if T.null root then "." else root)
        -- A root that is not there matches nothing, so the command
        -- succeeds with no output rather than failing.
        cmd = "if [ -e " <> q <> " ]; then find " <> q <> " -print; fi"
     in interpret pat cmd Nothing $ \_ out ->
          Right (globResult pat (map stripDot (lines' out)))
  where
    run cmd mStdin = do
      r <- try $ do
        (cp, cleanup, stopC, engineFailure) <- launch (mStdin /= Nothing) cmd
        (\x -> (x, engineFailure)) <$> (runQuietProcess stopC cp mStdin `finally` cleanup)
      pure $ case r of
        Left e ->
          Left (ioFailure EIoEnvResolve ("cannot launch " <> engineName (cbEngine backend) <> ": " <> T.pack (show (e :: IOException))))
        Right ((code, _, err), engineFailure)
          | Just msg <- engineFailure code err -> Left (ioFailure EIoEnvResolve msg)
        Right (ok, _) -> Right ok

    -- Run, and turn a non-zero exit into E-IO-FS carrying the
    -- command's own diagnosis of the path (spec 15.11). The contents
    -- of a file never reach a diagnostic: only stderr does.
    interpret p cmd mStdin f = do
      r <- run cmd mStdin
      pure $ case r of
        Left failure -> Left failure
        Right (code, out, err)
          | code == 0 -> f code out
          | otherwise -> Left (fsFailure summary p (T.strip err))

    shCmd = T.unwords

    lines' = filter (not . T.null) . T.lines . TE.decodeUtf8With TEE.lenientDecode

    stripDot t = maybe t id (T.stripPrefix "./" t)

-- | Run a process without emitting a command execution log, capturing
-- stdout as bytes so the caller decides how to decode it. Like
-- 'runLoggedProcess', it stops the process, and the named container,
-- when the run is abandoned (spec 8.7).
runQuietProcess :: IO () -> CreateProcess -> Maybe Text -> IO (Int, BS.ByteString, Text)
runQuietProcess stopC cp mStdin =
  withStoppableProcess
    cp {std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
    (stopProcess stopC)
    $ \(mIn, mOut, mErr, ph) -> do
      -- Feeding stdin runs alongside the reads: a child that writes
      -- while it is still being written to would otherwise deadlock.
      (_, (out, err)) <- concurrently (feed mIn) (concurrently (readAll mOut) (readAll mErr))
      exitCode <- waitForProcess ph
      let code = case exitCode of
            ExitSuccess -> 0
            ExitFailure n -> n
      pure (code, out, TE.decodeUtf8With TEE.lenientDecode err)
  where
    feed Nothing = pure ()
    feed (Just h) = do
      case mStdin of
        Just t -> BS.hPut h (TE.encodeUtf8 t)
        Nothing -> pure ()
      hClose h
    readAll Nothing = pure BS.empty
    readAll (Just h) = BS.hGetContents h

-- | Stop an abandoned command (spec 8.7): its container through the
-- engine first, which also ends the client that runs it, then the
-- process tree on the host.
stopProcess :: IO () -> ProcessHandle -> IO ()
stopProcess stopC ph = do
  stopC
  stopProcessTree stopGraceSeconds ph

-- | Quote one value as a single POSIX shell word.
shQuote :: Text -> Text
shQuote s = "'" <> T.replace "'" "'\\''" s <> "'"

-- | The directory a glob traversal starts from: the leading literal
-- components of the pattern, keeping it rooted where the pattern is.
globRoot :: Text -> Text
globRoot pat = (if T.isPrefixOf "/" pat then "/" else "") <> globPrefix pat

-- | Select the paths matching the pattern out of a traversal, sorted
-- so that the same pattern yields the same order in every environment
-- (spec 15.11).
globResult :: Text -> [Text] -> Value
globResult pat rels = textArray (sort (filter (matchGlob pat) (map logical rels)))
  where
    root = globRoot pat
    logical rel
      | T.null root = rel
      | T.isPrefixOf (root <> "/") rel || rel == root = rel
      | otherwise = root <> "/" <> rel

textArray :: [Text] -> Value
textArray = VArray . V.fromList . map VString

notUtf8 :: Text -> Text -> Text
notUtf8 summary p = "file is not valid UTF-8: '" <> p <> "' in " <> summary

-- | A filesystem failure naming the path and the environment it was
-- read in (spec 14.3, 15.11). The file's contents never appear here;
-- only the path and the cause do.
fsFailure :: Text -> Text -> Text -> LaskFailure
fsFailure summary p detail =
  ioFailure EIoFs $
    "cannot access '" <> p <> "' in " <> summary <> ": " <> cause
  where
    cause
      | T.null (T.strip detail) = "filesystem access failed"
      | otherwise = T.strip detail

-- | An IO exception as a short cause, without the GHC call detail
-- that means nothing to someone reading a task's diagnostics.
ioMessage :: IOException -> Text
ioMessage e
  | isDoesNotExistError e = "no such file or directory"
  | isPermissionError e = "permission denied"
  | isAlreadyExistsError e = "already exists"
  | isFullError e = "no space left on device"
  | otherwise = T.pack (ioeGetErrorString e)
