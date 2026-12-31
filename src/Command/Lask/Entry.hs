{-# LANGUAGE OverloadedStrings #-}

-- | CLI entry points: subcommand implementations, stdin capture,
-- diagnostics output and exit-code mapping (spec 9, 11, 14.8).
module Command.Lask.Entry
  ( runRootCommand,
  )
where

import Command.Lask.ArgCodec
import Command.Lask.Common
import Command.Lask.Project (cmdDepsAdd, cmdDepsGraph, cmdDepsList, cmdDepsRm, cmdEnvsAccess, cmdEnvsCommands, cmdEnvsFiles, cmdEnvsList, cmdEnvsNetwork, cmdEnvsSecrets, cmdSync)
import Command.Lask.Complete (completionScript)
import Command.Lask.Fmt (cmdFmt)
import Command.Lask.Envs (EnvRef (..), collectEnvReadsFrom, collectEnvRefsFrom, reachableDecls, readsStdin)
import Command.Lask.Secrets (Scope (..), secretsCheck, secretsList)
import Language.Lask.Confirm (Prompt (..), confirmationFor, describeRule, ruleFor)
import Language.Lask.Core.AST (Core (..))
import Command.Lask.Help
import Command.Lask.Locate (locateEntry)
import Command.Lask.Options
import Data.Functor.Const (Const (..))
import Data.Monoid (First (..))
import System.Directory (doesFileExist)
import Control.Exception (IOException, SomeException, catch, finally, fromException, toException, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (nub, sortOn)
import Data.Maybe (catMaybes, isJust, isNothing, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Map.Strict as Map
import Data.Scientific (FPFormat (Generic), formatScientific, toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Version (showVersion)
import qualified Language.LSP.Lask as LSP
import Language.Lask (Compiled (..), Partial (..), compileFile, compileFilePartial, compileFileUnconstrained)
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Module.Resolve (entryPublicValues, internalDeclaredIn)
import Language.Lask.Diagnostic (Advisory (..))
import Language.Lask.Doc (DocComment, docBlockAbove, emptyDoc, parseDoc)
import Language.Lask.Core.Access (SVal (..), boundsOf, boundsTable, checkCommandEnv, checkInvocation, withinConstraints)
import Language.Lask.Core.Refine (cliRefinementErrors)
import Language.Lask.Runtime.Guard (WithinMissed (..), guardWith, noGuard)
import Language.Lask.Elaborate (CoreDecl (..), CoreProgram (..), StaticParams (..), isTemplate, specName)
import Language.Lask.ErrorCode
import Language.Lask.Lexer (lexTokensWithComments)
import Language.Lask.Obs.CommandLog
import Language.Lask.Obs.Summary (Subject (..))
import Command.Lask.Observe (Observation (..), Severity (..), resolveTrace, withObservation)
import Command.Lask.Otel (cmdOtelServe, cmdOtelStop)
import Language.Lask.Obs.Events (TraceId, encodeEvent, noSink)
import Language.Lask.Repl (runRepl)
import Language.Lask.Runtime.Environment
import Command.Lask.Images (commandImage, evalCommandEnv, loadPins, lockedImages, missingCommands)
import Language.Lask.Deps.Lock (LockImage (..))
import Language.Lask.Runtime.Container (ContainerBackend, resolveBackend)
import Language.Lask.Runtime.Image (ImagePins, Recipe (..), imageExists, recipeSource, recipeTag, resolveRegistry)
import Language.Lask.Builtins.Impl (RtHooks (..))
import Language.Lask.SecretStore.Resolve (newSecretResolver, readEnvVar, readEnvVarUnresolved)
import Language.Lask.Obs.ExecLog (jsonLogSink, textLogSink)
import Language.Lask.Runtime.AsyncTrack (AsyncSite (..), AsyncTracker (..), newAsyncTracker, renderSite)
import Language.Lask.Runtime.CancelScope (cancelScope, withScope)
import Language.Lask.Runtime.Eval (RtCtx (..), applyDeclared, applyValue, mkRtCtx, topValue)
import Language.Lask.Runtime.Context (Runtime (..), endRuntime, newRuntime)
import Language.Lask.Runtime.Secrets (maskFailure)
import Language.Lask.Runtime.Shutdown (Interrupted (..), signalName, withGracefulShutdown)
import Language.Lask.Runtime.Value
import Language.Lask.Serialize (encodeValue, encodeValuePretty, failureMessage, renderValueText)
import Language.Lask.Span (Position (..), Span (..))
import qualified Language.Lask.Syntax.AST as AST
import Language.Lask.Types (Type (..), renderType)
import Language.Lask.Suggest (suggest)
import Language.Lask.Utils (Pretty (pretty), cliPath, namespacesOf, readSourceFile, terminalText)
import Paths_lask (version)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.IO (hFlush, hIsTerminalDevice, hPutStrLn, stderr, stdin)

runRootCommand :: RootCommand -> IO ()
runRootCommand given = do
  cmd <- commonOpts locate given
  mapM_ requireEntry (needsEntry cmd)
  runResolved cmd
  where
    locate o
      | optModuleGiven o = pure o
      | otherwise = (\p -> o {optModule = p}) <$> locateEntry

-- | The common options of a command that reads the entry module. @fmt@
-- formats files whether or not one is there, @deps@ works on
-- @lask.json@, and @secrets@ on the environment variables too. @repl@
-- starts from an empty module when none is found (spec 11.9), but not
-- when @--module@ names one that is not there.
needsEntry :: RootCommand -> Maybe CommonOpts
needsEntry cmd = case cmd of
  CmdFmt _ -> Nothing
  CmdRepl o | not (optModuleGiven o) -> Nothing
  CmdDepsList _ -> Nothing
  CmdDepsGraph {} -> Nothing
  CmdDepsAdd {} -> Nothing
  CmdDepsRm {} -> Nothing
  CmdSecretsList _ -> Nothing
  CmdSecretsCheck _ -> Nothing
  _ -> getFirst (getConst (commonOpts (Const . First . Just) cmd))

-- | A usage error when the entry module is not there (spec 11.1),
-- before a command tries to read it.
requireEntry :: CommonOpts -> IO ()
requireEntry opts = do
  present <- doesFileExist (optModule opts)
  unless present . usageError opts $
    if optModuleGiven opts
      then "no such module: " <> T.pack (optModule opts)
      else "no main.lask in this directory or any directory above it; a Lask project is a directory with a main.lask file, and --module names another entry module"

runResolved :: RootCommand -> IO ()
runResolved cmd = case cmd of
  CmdLspServe -> LSP.serve >> pure ()
  CmdOtelServe o -> cmdOtelServe o
  CmdOtelStop -> cmdOtelStop
  CmdCheck opts -> cmdCheck opts
  CmdFmt fmtOpts -> cmdFmt fmtOpts
  CmdRun runOpts -> cmdRunEval False runOpts
  CmdEval runOpts -> cmdRunEval True runOpts
  CmdRepl opts -> cmdRepl opts
  CmdEnvsList envsOpts -> cmdEnvsList (envsCommon envsOpts) (envsFunction envsOpts)
  CmdEnvsCommands envsOpts verbose -> cmdEnvsCommands (envsCommon envsOpts) (envsFunction envsOpts) verbose
  CmdEnvsFiles envsOpts verbose -> cmdEnvsFiles (envsCommon envsOpts) (envsFunction envsOpts) verbose
  CmdEnvsNetwork envsOpts -> cmdEnvsNetwork (envsCommon envsOpts) (envsFunction envsOpts)
  CmdEnvsAccess envsOpts -> cmdEnvsAccess (envsCommon envsOpts) (envsFunction envsOpts)
  CmdEnvsSecrets envsOpts -> cmdEnvsSecrets (envsCommon envsOpts) (envsFunction envsOpts)
  CmdSync opts frozen prune fn -> cmdSync opts frozen prune fn
  CmdDepsList opts -> cmdDepsList opts
  CmdDepsGraph opts name depth -> cmdDepsGraph opts name depth
  CmdDepsAdd opts name source -> cmdDepsAdd opts name source
  CmdDepsRm opts name -> cmdDepsRm opts name
  CmdSecretsList o -> cmdSecrets False o
  CmdSecretsCheck o -> cmdSecrets True o
  CmdCmd cmdOpts -> cmdCmd cmdOpts
  CmdCompletion sh -> TIO.putStr (completionScript sh)
  CmdVersion -> cmdVersion

-- version ---------------------------------------------------------------------

cmdVersion :: IO ()
cmdVersion = putStrLn ("lask " ++ showVersion version)

-- check ---------------------------------------------------------------------

cmdCheck :: CommonOpts -> IO ()
cmdCheck opts = do
  r <- compileFile (optModule opts)
  case r of
    Left ds -> do
      TIO.putStrLn (jsonOut opts (renderDiags (outputJson opts) ds))
      exitWith (ExitFailure 1)
    -- Advisories are reported alongside a valid module and leave the
    -- exit code at 0 (spec 14.2).
    Right compiled -> do
      let advisories = cpAdvisories (compiledCore compiled)
      if outputJson opts
        then TIO.putStrLn (jsonOut opts (TE.decodeUtf8 (BL.toStrict (A.encode (map advisoryJson advisories)))))
        else do
          mapM_ (putStrLn . pretty) advisories
          putStrLn "the module is valid"
      exitSuccess

-- run / eval -----------------------------------------------------------------

cmdRunEval :: Bool -> RunOpts -> IO ()
cmdRunEval printResult runOpts
  -- Help never evaluates anything, so it is decided before the module
  -- is compiled for execution (spec 11.6).
  | runHelp runOpts || helpAfterFunction (runArgs runOpts) =
      cmdHelp (if printResult then "eval" else "run") runOpts
cmdRunEval printResult runOpts = do
  let opts = runCommon runOpts
  skipStatic <- skipStaticWithin
  compiled <- if skipStatic then compileUnconstrainedOrExit opts else compileOrExit opts
  -- The state of the one run this command makes (issue #285).
  rt <- newRuntime
  let core = compiledCore compiled
      baseDir = cpBaseDir core

  rawName <- case runFunction runOpts of
    Just n -> pure n
    Nothing -> usageError opts "no function specified (use --help to list the module's functions)"
  -- The function path: the name, or the namespaces the module
  -- publishes and a name in the last of them, as words (spec 11.2).
  let path = cliFunctionPath (cliNamespaces compiled) (rawName : runArgs runOpts)
      fnName = fpName path
  -- The public functions of the module, re-exported ones included: a
  -- declaration marked `internal` is not part of any surface (spec 5),
  -- and a plain value binding is not a function (11.2).
  (key0, cd0) <- cliFunction opts compiled path

  -- Which keyword arguments are flags depends on their types, so the
  -- tokens are split against the parameters (spec 11.2).
  let (optionArgs, plainArgs) = splitArgSeparator (fpRest path)
      parseArgs ps = case parseCliArgs (flagNames ps) optionArgs of
        Right as -> pure (as <> map CliPos plainArgs)
        Left e -> usageError opts e

  let orUsageError = either (usageError opts) pure
      orBindError = either (uncurry (usageErrorSuggesting opts)) pure
  ((posVals, kwVals), inst) <- case cdParams cd0 of
    -- A declaration with type parameters is invoked with each one
    -- decoded at the widest type it admits, and a named bound checked
    -- against what was decoded (spec 11.2): a bounded parameter is not
    -- opaque inside the body, which may compare or sort it (4.4).
    Just params -> do
      let cliParams = instantiateForCli (cdTypeVars cd0) (cdBounds cd0) params
      cliArgs <- parseArgs cliParams
      bound <- orBindError (bindCliArgs cliParams (runArgDecode runOpts) cliArgs)
      inst <- orUsageError (uncurry (checkCliBounds (cpInstances core) (cdBounds cd0) params) bound)
      pure (bound, inst)
    Nothing -> fmap (\b -> (b, [])) $ case cdType cd0 of
      TyFun paramTys _ -> do
        -- A function-typed value declaration: positional only
        -- (spec 11.2, example 16.3).
        let valueParams = StaticParams (zip (map (const "arg") paramTys) paramTys) Nothing [] []
        cliArgs <- parseArgs valueParams
        orBindError (bindCliArgs valueParams (runArgDecode runOpts) cliArgs)
      _ -> usageError opts ("'" <> fnName <> "' is not a callable function")
  -- A declaration with a class bound runs as specialized at the types
  -- the arguments gave its bounded parameters (spec 4.6, 11.2).
  (key, cd) <- case inst of
    _ | not (isTemplate cd0) -> pure (key0, cd0)
    [] -> usageError opts ("'" <> fnName <> "' orders by an instance, and the arguments do not say at which type")
    _ ->
      let key' = (fst key0, specName (snd key0) inst)
       in maybe (usageError opts ("'" <> fnName <> "' has no specialization at " <> T.intercalate ", " (map (renderType . snd) inst))) (pure . (,) key') (Map.lookup key' (cpDecls core))

  -- An argument that breaks the refinement of its parameter is a
  -- usage error, found before anything runs (spec 4.7, 11.2).
  let givenArgs = zip (maybe [] (map fst . spPositional) (cdParams cd)) posVals <> kwVals
  case cliRefinementErrors core cd givenArgs of
    [] -> pure ()
    e : _ -> usageError opts e
  -- A declared program its image lacks fails every command that runs
  -- it, so nothing is run (spec ch. 5).
  images <- lockedImages core
  missingNow <- missingCommands core images [(cdModule d, cdName d) | d <- reachableDecls core key]
  case missingNow of
    [] -> pure ()
    missing -> do
      traceId <- fst <$> resolveTrace opts
      failureExit rt opts traceId (ioFailure EIoCommandMissing (missingMessage missing))
  -- What the function leaves to its parameters is checked against the
  -- access constraints covering it with what the command line gives
  -- them, before anything is evaluated (spec 10.11).
  let positionalNames = maybe [] (map fst . spPositional) (cdParams cd)
      given = [(n, sv) | (n, v) <- zip positionalNames posVals <> kwVals, Just sv <- [staticOf v]]
      cons = snd (withinConstraints (compiledProgram compiled))
  case if skipStatic then [] else checkInvocation cons core key given of
    [] -> pure ()
    ds -> do
      TIO.hPutStrLn stderr (renderDiagsLines (optLogJson opts) ds)
      exitWith (ExitFailure 1)
  -- Before anything is evaluated, and before stdin is read: a refused
  -- confirmation leaves nothing half done (spec 11.2).
  confirmOrExit opts (runConfirm runOpts) compiled fnName key cd posVals kwVals
  -- Read only by a function that can refer to it: a program that
  -- never names stdin cannot tell it was left unread (9.2), and a
  -- script that starts lask with stdin open, as a CI step or a
  -- process manager does, would otherwise wait on it for nothing.
  stdinText <- if readsStdin core key then readStdinOrExit opts else pure ""
  trace@(traceId, _) <- resolveTrace opts
  -- One serialized stderr line writer shared by command logs and
  -- execution events, so concurrent emitters never interleave.
  writeErr <- newLineWriter stderr
  -- The run is observed, by its summary and its trace, however it
  -- ends (spec 12.9, 12.10).
  flip finally (endRuntime rt) . withObservation (runObs runOpts) opts trace writeErr (if printResult then "eval" else "run") (SubjectFunction fnName) (fst key) $ \ob -> do
    let -- Command execution logs relay to stderr in real time
        -- (spec 12.3); JSON Lines under --log-format json (12.2).
        -- The summary and the trace are read off the same log (12.9,
        -- 12.10).
        cmdLogSink =
          obCommandLog ob $
            if optLogJson opts then jsonCommandLog traceId writeErr else textCommandLog writeErr
    -- Images resolve through the lock, and are never pulled or built
    -- here (spec 10.3, 10.4).
    pins <- loadPins core
    backend <- resolveBackend
    -- A command's span has the call that ran it as its parent (12.10).
    runnerIn <- mkCommandRunnerIn rt backend pins baseDir cmdLogSink
    let runner = runnerIn (Just (obRootSpan ob))
    fileRunner <- mkFileRunner rt backend pins baseDir
    sessions <- mkSessionOpener rt backend pins baseDir
    let -- `log` (spec 15.12) writes execution log lines to stderr,
        -- through the same serialized writer as the command logs.
        logSink
          | optLogJson opts = jsonLogSink traceId (A.object [("module", A.String (T.pack (fst key))), ("function", A.String (snd key))]) writeErr
          | otherwise = textLogSink writeErr
        -- And to the collector, with the call each line is written in
        -- (12.11).
        logIn = obExecLog ob logSink
    tracker <- newAsyncTracker
    secrets <- newSecretResolver
    ctx0 <- mkRtCtx rt core stdinText (RtHooks runner fileRunner sessions (logIn (Just (obRootSpan ob))) tracker (readEnvVar (runtimeSecrets rt) secrets) noGuard)
    let sink
          | optLogJson opts = writeErr . encodeEvent
          | otherwise = noSink
        ctx = ctx0 {rtTraceId = traceId, rtEmit = obEvents ob sink, rtSpan = Just (obRootSpan ob), rtRunnerIn = Just runnerIn, rtLogIn = Just logIn, rtBounds = boundsTable cons core}
    -- A signal abandons the evaluation as a timeout abandons its body:
    -- its commands are stopped and its finally blocks run, and the
    -- computations it started are cancelled with it (spec 11.12). They
    -- all belong to one scope opened here, which is what is cancelled.
    stopped <- withGracefulShutdown (runtimeProcesses rt) . withScope (runtimeScopes rt) $ \root -> do
      outcome <- try $ do
        -- A use the run-time cross-check refuses ends the run, whatever
        -- would have caught a failure (spec 10.11).
        result <- (`catch` \(WithinMissed lf) -> pure (Left lf)) . try $ do
          fv <- topValue ctx key
          case fv of
            -- A declaration that holds a function made elsewhere is
            -- called through its type alone (spec 11.2).
            VClosure _ -> (if isJust (cdParams cd) then applyDeclared else applyValue) ctx fv posVals kwVals
            VBuiltin _ -> applyValue ctx fv posVals kwVals
            v
              | null posVals && null kwVals -> pure v
              | otherwise -> applyValue ctx fv posVals kwVals
        -- A computation nothing awaited is waited for rather than cut
        -- short by the end of the process, and reported (spec 6.3). One
        -- that failed fails the run, with the first such failure in the
        -- order the computations were started, unless the run failed
        -- already: a failure nobody awaited is not lost.
        unawaited <- drainUnawaited tracker
        forM_ unawaited $ \u -> do
          masked <- maskOutcome rt u
          writeErr (unawaitedDiagnostic opts traceId masked)
          obDiagnostic ob SevWarn (advisoryText WAsyncUnawaited) "runtime" (unawaitedDiagnostic opts {optLogJson = False} traceId masked)
        let failures = [unawaitedFailure ex | (_, Left ex) <- unawaited]
        pure $ case (result, failures) of
          (Right _, lf : _) -> Left lf
          _ -> result
      case outcome of
        Right result -> pure (Right result)
        Left (Interrupted sig) -> do
          -- Cancelled, and so not reported as never awaited (6.3).
          cancelScope (runtimeScopes rt) root >>= mapM_ (trackAwaited tracker)
          pure (Left sig)
    result <- case stopped of
      Right r -> pure r
      Left sig -> do
        obInterrupted ob
        failureExitReporting (obDiagnostic ob) rt opts traceId $
          LaskFailure
            (Just ERuntimeInterrupted)
            (errorValue (fromIntegral (128 + fromIntegral sig :: Int)) ("the run was stopped by " <> signalName sig))
            []
            Nothing
    case result of
      Left lf -> failureExitReporting (obDiagnostic ob) rt opts traceId lf
      Right v -> do
        when printResult $ case v of
          VVoid -> pure ()
          _ -> TIO.putStrLn (encodeResult (outputFormat OutputJson (runCommon runOpts)) v)
        exitSuccess

-- | Whether the access constraints are left to the run-time
-- cross-check alone (spec 10.11): set only by the tests of that check,
-- which have no program static verification lets through to break it.
skipStaticWithin :: IO Bool
skipStaticWithin = (== Just "1") <$> lookupEnv "LASK_TEST_SKIP_STATIC_WITHIN"

-- | 'compileOrExit' without the static check of the access
-- constraints, for 'skipStaticWithin'.
compileUnconstrainedOrExit :: CommonOpts -> IO Compiled
compileUnconstrainedOrExit opts = do
  r <- compileFileUnconstrained (optModule opts)
  case r of
    Right compiled -> pure compiled
    Left ds -> do
      TIO.hPutStrLn stderr (renderDiagsLines (optLogJson opts) ds)
      exitWith (ExitFailure 1)

-- | A value the command line gave, as the static reading of 10.11
-- holds it.
staticOf :: Value -> Maybe SVal
staticOf v = case v of
  VString t -> Just (SStr t)
  VBool b -> Just (SBool b)
  VNull -> Just SNull
  VNumber n -> Just (SNum (T.pack (formatScientific Generic Nothing n)))
  VArray xs -> SArr <$> mapM staticOf (V.toList xs)
  VMap m -> SMap <$> (mapM (traverse staticOf) . Map.toAscList =<< stringKeyed m)
  VRecord m -> SRec <$> mapM (traverse staticOf) (Map.toAscList m)
  _ -> Nothing

-- | A computation's outcome with the failure it ended in masked, for
-- the advisory that reports it (spec 12.8).
maskOutcome :: Runtime -> (AsyncSite, Either SomeException Value) -> IO (AsyncSite, Either SomeException Value)
maskOutcome rt (site, Left ex)
  | Just lf <- fromException ex = (\m -> (site, Left (toException m))) <$> maskFailure (runtimeSecrets rt) lf
maskOutcome _ outcome = pure outcome

-- | The failure of a computation nothing awaited, as the run's own
-- (spec 6.3).
unawaitedFailure :: SomeException -> LaskFailure
unawaitedFailure ex = case fromException ex of
  Just lf -> lf
  Nothing
    | Just (WithinMissed lf) <- fromException ex -> lf
  Nothing -> LaskFailure Nothing (errorValue 1 (T.pack (show ex))) [] Nothing

-- | The advisory @W-ASYNC-UNAWAITED@ (spec 6.3, 14.2) for one
-- computation that was never awaited, with how it ended.
unawaitedDiagnostic :: CommonOpts -> TraceId -> (AsyncSite, Either SomeException Value) -> Text
unawaitedDiagnostic opts traceId (site, outcome)
  | optLogJson opts =
      TE.decodeUtf8 . BL.toStrict . A.encode . A.object $
        [ ("code", A.String code),
          ("severity", "warning"),
          ("stage", "runtime"),
          ("message", A.String message),
          ("traceId", A.String traceId)
        ]
          <> [ ( "location",
                 A.object
                   [ ("file", A.String (T.pack (siteModule site))),
                     ("line", A.toJSON l),
                     ("column", A.toJSON c)
                   ]
               )
             | Just (l, c) <- [sitePosition site]
             ]
          <> [("failure", A.object [("code", A.String fc), ("message", A.String fm)]) | Left (fc, fm, _) <- [ended]]
  | otherwise = code <> ": " <> message
  where
    code = advisoryText WAsyncUnawaited
    ended = case outcome of
      Right _ -> Right ()
      Left ex -> Left $ case fromException ex of
        Just lf -> (maybe "E-RUNTIME" codeText (lfCode lf), failureMessage lf, Just (exitCodeOf (lfError lf)))
        Nothing -> ("E-RUNTIME", T.pack (show ex), Nothing)
    message =
      "the async at "
        <> renderSite site
        <> " was never awaited; it was waited for at the end of the run and "
        <> either failed (const "completed") ended
    failed (fc, fm, exit) =
      "failed with "
        <> fc
        <> maybe "" (\n -> " (exit code " <> T.pack (show n) <> ")") exit
        <> (if T.null (T.strip fm) then "" else ": " <> fm)

-- help (spec 11.6) -------------------------------------------------------------

-- | @--help@ after the function name is the one exception to the
-- argument boundary rule (spec 11.2). Only a standalone token counts,
-- and the scan stops at @--@ so that a literal @--help@ can still be
-- passed to the function.
helpAfterFunction :: [Text] -> Bool
helpAfterFunction = elem "--help" . takeWhile (/= argSeparator)

-- | Split at the @--@ marker: the tokens before it may be keyword
-- arguments, and everything after it is a plain positional argument
-- (spec 11.2), so that a value such as @-x@ can still be passed.
splitArgSeparator :: [Text] -> ([Text], [Text])
splitArgSeparator args = case break (== argSeparator) args of
  (before, _ : after) -> (before, after)
  _ -> (args, [])

cmdHelp :: Text -> RunOpts -> IO ()
cmdHelp subcommand runOpts = do
  let opts = runCommon runOpts
  (diags, partial) <- compileFilePartial (optModule opts)
  -- Static errors do not hide the help; a module that does not
  -- compile is exactly when its usage is wanted (spec 11.6).
  unless (null diags) $
    TIO.hPutStrLn stderr (renderDiagsLines (optLogJson opts) diags)
  src <- either (const "") id <$> try' (readSourceFile (optModule opts))
  let core = partialCore partial
      path = optModule opts
      entry = maybe path cpEntry core
      comments = either (const []) snd (lexTokensWithComments path src)
      ownDecls =
        [ (n, d)
        | m <- maybe [] pure (partialModule partial),
          d <- AST.moduleDecls m,
          Just n <- [declaredName d],
          not (n `Set.member` maybe Set.empty cpInternal core)
        ]
  -- The public functions of the module, re-exported ones included
  -- (spec 11.6), each described from the file that declares it: that
  -- is where its documentation comment and its parameters are written.
  -- Without a loaded program only the module's own are known.
  declsByName <- case partialProgram partial of
    Nothing -> pure [(n, HelpSource path src comments d (entry, n)) | (n, d) <- ownDecls]
    Just prog ->
      fmap catMaybes . forM (entryPublicValues prog (partialScopes partial)) $ \(n, key@(defPath, defName)) ->
        if defPath == progEntry prog
          then pure ((\d -> (n, HelpSource path src comments d key)) <$> lookup defName ownDecls)
          else do
            defSrc <- either (const "") id <$> try' (readSourceFile defPath)
            let defComments = either (const []) snd (lexTokensWithComments defPath defSrc)
                defDecl = do
                  lm <- Map.lookup defPath (progModules prog)
                  listToMaybe [d | d <- AST.moduleDecls (lmModule lm), declaredName d == Just defName]
            pure ((\d -> (n, HelpSource defPath defSrc defComments d key)) <$> defDecl)
  let coreOf key = core >>= Map.lookup key . cpDecls
      -- The name is the one the module publishes, which a renaming
      -- re-export makes different from the declaration's.
      helpOf envs (n, HelpSource hp hsrc hcomments d key) =
        (buildFunctionHelp hp hsrc d (coreOf key) (docFor hsrc hcomments d) envs)
          { fhName = n,
            fhConfirm = do
              prog <- partialProgram partial
              describeRule . snd <$> ruleFor prog (partialScopes partial) key
          }

  case runFunction runOpts of
    -- The option help is always available, whatever state the module
    -- is in; only the function list depends on it (spec 11.6).
    Nothing -> do
      putStrLn (runOptionsHelp (T.unpack subcommand))
      let listing = map (helpOf []) declsByName
      case (outputJson opts, listing) of
        (True, _) -> TIO.putStrLn (jsonOut opts (encodeJsonText (renderListJson path listing)))
        (False, []) -> pure ()
        (False, _) -> do
          let rendered = renderListText path listing
          unless (T.null rendered) $ TIO.putStrLn ("\n" <> rendered)
      exitSuccess
    Just rawName -> do
      -- Without a parse there are no declarations to describe.
      when (isNothing (partialModule partial)) $ exitWith (ExitFailure 1)
      let namespaces = namespacesOf (map fst declsByName)
          path' = cliFunctionPath namespaces (rawName : runArgs runOpts)
          fnName = fpName path'
          shown = T.unwords (fpWords path')
      -- Help is for what the command line can call: a plain value
      -- binding has none (spec 11.2, 11.6).
      let isFunction (n, h) = fhFunction (helpOf [] (n, h))
          -- Without a loaded program only the entry module's own
          -- internal names are known.
          internalDeclaredIn' n = case partialProgram partial of
            Just prog -> internalDeclaredIn prog n
            Nothing
              | n `Set.member` maybe Set.empty cpInternal core -> Just entry
              | otherwise -> Nothing
      -- A namespace has the list of the functions it holds, as the
      -- module has the list of its own (spec 11.6).
      when (fnName `Set.member` namespaces) $ do
        let listing = [helpOf [] d | d@(n, _) <- declsByName, (fnName <> ".") `T.isPrefixOf` n]
        if outputJson opts
          then TIO.putStrLn (jsonOut opts (encodeJsonText (renderListJson path listing)))
          else TIO.putStrLn (renderListText (T.unpack (cliPath fnName)) listing)
        exitSuccess
      found <- case lookup fnName declsByName of
        Just h
          | isFunction (fnName, h) -> pure h
          | otherwise -> notAFunction opts shown
        Nothing
          | Just declaredIn <- internalDeclaredIn' fnName -> internalFunction opts shown declaredIn
          | otherwise -> noSuchFunction opts shown [n | d@(n, _) <- declsByName, isFunction d]
      let envs = case core of
            -- Ordered as envs list orders them (spec 11.4): the host
            -- first, then by notation.
            Just c -> nub (sortOn (\r -> (refKind r /= "local", refHead r)) (collectEnvRefsFrom c (hsKey found)))
            Nothing -> []
          fh = helpOf envs (fnName, found)
      if outputJson opts
        then TIO.putStrLn (jsonOut opts (encodeJsonText (renderHelpJson fh)))
        else TIO.putStr (renderHelpText subcommand fh)
      exitSuccess
  where
    try' :: IO Text -> IO (Either IOError Text)
    try' = try

    -- Help is read-only: an unreadable or malformed environment file
    -- costs the environment targets, not the help.

-- | Where the help of one public function is read from: the file
-- that declares it, its text and comments, the declaration, and its
-- key in the core program.
data HelpSource = HelpSource
  { _hsPath :: FilePath,
    _hsSrc :: Text,
    _hsComments :: [Span],
    _hsDecl :: AST.Decl,
    hsKey :: (FilePath, Text)
  }

declaredName :: AST.Decl -> Maybe Text
declaredName d = case AST.declF d of
  AST.DValue n _ _ _ -> Just n
  AST.DFunction n _ _ _ _ _ -> Just n
  _ -> Nothing

-- | The documentation comment directly above a declaration (spec 3.1).
docFor :: Text -> [Span] -> AST.Decl -> DocComment
docFor src comments decl = case AST.declSpan decl of
  Span (Position _ l _) _ -> maybe emptyDoc parseDoc (docBlockAbove src comments l)
  NoSpan -> emptyDoc

encodeResult :: OutputFormat -> Value -> Text
encodeResult enc v = case enc of
  OutputJson -> encodeValue v
  OutputPrettyJson -> encodeValuePretty v
  OutputText -> renderValueText v

-- | Uncaught failure: report to stderr (with the collected stack
-- trace, spec 12.3) and exit with the error value's code, normalized
-- to 1..255 (spec 8.10, 11.3).
failureExit :: Runtime -> CommonOpts -> TraceId -> LaskFailure -> IO a
failureExit = failureExitReporting (\_ _ _ _ -> pure ())

-- | 'failureExit', also reporting the diagnostic, as text, to an
-- observation of the run (spec 12.11).
failureExitReporting :: (Severity -> Text -> Text -> Text -> IO ()) -> Runtime -> CommonOpts -> TraceId -> LaskFailure -> IO a
failureExitReporting report rt opts traceId uncaught = do
  -- The message of a failed command is its stderr, so a secret it
  -- printed is in the failure as much as in the relayed lines (12.8).
  lf <- maskFailure (runtimeSecrets rt) uncaught
  let codeLabel = maybe "E-RUNTIME" codeText (lfCode lf)
      -- Stage discriminates error-diagnostic lines in the JSON Lines
      -- stream (spec 12.2: code + stage).
      stage = case lfCode lf of
        Just c
          | c `elem` [EIoStdinRead, EIoEnvResolve, EIoImageMissing, EIoImageDigest, EIoCommandMissing, EIoFs, EIoDataDecode] ->
              StageIo
        _ -> StageRuntime
      msg = failureMessage lf
  report SevError codeLabel (stageText stage) . T.intercalate "\n" $
    (codeLabel <> ": " <> msg)
      : if null (lfFrames lf) then [] else "stack trace (innermost first):" : map ("  at " <>) (lfFrames lf)
  if optLogJson opts
    then
      hPutStrLn stderr . T.unpack . TE.decodeUtf8 . BL.toStrict . A.encode $
        A.object
          [ ("code", A.String codeLabel),
            ("stage", A.String (stageText stage)),
            ("message", A.String msg),
            ("traceId", A.String traceId),
            ("error", A.String (encodeValue (lfError lf))),
            ("frames", A.toJSON (lfFrames lf))
          ]
    else do
      TIO.hPutStrLn stderr (terminalText (codeLabel <> ": " <> msg))
      unless (null (lfFrames lf)) $ do
        hPutStrLn stderr "stack trace (innermost first):"
        mapM_ (TIO.hPutStrLn stderr . terminalText . ("  at " <>)) (lfFrames lf)
  exitWith (ExitFailure (exitCodeOf (lfError lf)))

exitCodeOf :: Value -> Int
exitCodeOf v = case v of
  VRecord m
    -- Read exactly, as the Scientific it is: through a Double, a code
    -- such as 7.0000000000000001 would round to the integer 7.
    | Just (VNumber n) <- Map.lookup "code" m,
      Just i <- (toBoundedInteger n :: Maybe Int),
      i >= 1 && i <= 255 ->
        i
  _ -> 1

-- repl -----------------------------------------------------------------------

cmdRepl :: CommonOpts -> IO ()
cmdRepl opts = runRepl (optModule opts)

-- secrets ----------------------------------------------------------------------

-- | @lask secrets list@ \/ @check@ (spec 11.10). Without a function,
-- every variable; with one, the variables it reads by name, and every
-- variable when a name it reads is computed. The module is compiled
-- only when a function is named, so the command also works outside a
-- project.
cmdSecrets :: Bool -> SecretsOpts -> IO ()
cmdSecrets isCheck o = do
  let opts = secretsCommon o
  env <- Map.fromList <$> getEnvironment
  scope <- case secretsFunction o of
    [] -> pure AllVariables
    ws -> do
      compiled <- compileOrExit opts
      (key, _) <- cliFunctionNamed opts compiled ws
      pure (maybe AllVariables (OnlyVariables (T.unwords ws)) (collectEnvReadsFrom (compiledCore compiled) key))
  if isCheck
    then secretsCheck (outputFormat OutputText opts) (secretsRead o) env scope
    else secretsList (outputFormat OutputText opts) env scope

-- Shared helpers -----------------------------------------------------------------

-- | The confirmation the project file asks for before this call
-- (spec 5, 11.2). Asked at the terminal when stdin and stderr are
-- terminals; @--confirm@ approves it instead, unless @LASK_CONFIRM=tty@
-- says that only a typed confirmation counts. Exits 4 when refused.
confirmOrExit :: CommonOpts -> Bool -> Compiled -> Text -> (FilePath, Text) -> CoreDecl -> [Value] -> [(Text, Value)] -> IO ()
confirmOrExit opts approved compiled fnName key cd posVals kwVals = do
  mode <- lookupEnv "LASK_CONFIRM"
  ttyOnly <- case mode of
    Nothing -> pure False
    Just "" -> pure False
    Just "tty" -> pure True
    Just other -> usageError opts ("LASK_CONFIRM must be 'tty', not '" <> T.pack other <> "'")
  when (approved && ttyOnly) $
    usageError opts "--confirm is not accepted while LASK_CONFIRM=tty; confirm at the terminal"
  let prompt = do
        (_, rule) <- ruleFor (compiledProgram compiled) (compiledScopes compiled) key
        confirmationFor fnName rule cd posVals kwVals
  case prompt of
    Nothing -> pure ()
    Just _ | approved -> pure ()
    Just p -> do
      terminal <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stderr
      unless terminal . notConfirmed p $
        "there is no terminal to confirm at; pass --confirm to approve"
          <> (if ttyOnly then " (not accepted while LASK_CONFIRM=tty)" else "")
      TIO.hPutStr stderr . terminalText $
        promptFunction p
          <> " will run"
          <> (if null (promptMatched p) then "" else " with " <> T.intercalate ", " (promptMatched p))
          <> ".\nType '"
          <> promptPhrase p
          <> "' to continue: "
      hFlush stderr
      typed <- try TIO.getLine :: IO (Either IOException Text)
      case typed of
        Right t | T.strip t == promptPhrase p -> pure ()
        Right _ -> notConfirmed p "what was typed does not match"
        Left _ -> notConfirmed p "the input ended"
  where
    notConfirmed p why = do
      let msg = "'" <> promptFunction p <> "' was not confirmed (expected '" <> promptPhrase p <> "'): " <> why
      if optLogJson opts
        then
          TIO.hPutStrLn stderr . TE.decodeUtf8 . BL.toStrict . A.encode $
            A.object [("code", A.String (codeText ECliNotConfirmed)), ("message", A.String msg)]
        else TIO.hPutStrLn stderr (codeText ECliNotConfirmed <> ": " <> msg)
      exitWith (ExitFailure 4)

-- | Read standard input whole (spec 9.2). A read that fails is
-- @E-IO-STDIN-READ@; bytes that are not UTF-8 are a decoding error,
-- @E-IO-DATA-DECODE@ (9.4). Either is exit 3.
readStdinOrExit :: CommonOpts -> IO Text
readStdinOrExit opts = do
  isTty <- hIsTerminalDevice stdin
  if isTty
    then pure ""
    else do
      read' <- try BS.getContents :: IO (Either IOException BS.ByteString)
      case read' of
        Left e -> failWith EIoStdinRead ("cannot read stdin: " <> T.pack (show e))
        Right bytes -> case TE.decodeUtf8' bytes of
          Right t -> pure t
          Left _ -> failWith EIoDataDecode "stdin is not valid UTF-8"
  where
    failWith code msg = do
      if optLogJson opts
        then
          TIO.hPutStrLn stderr . TE.decodeUtf8 . BL.toStrict . A.encode $
            A.object [("code", A.String (codeText code)), ("message", A.String msg)]
        else TIO.hPutStrLn stderr (terminalText (codeText code <> ": " <> msg))
      exitWith (ExitFailure 3)

-- | An advisory in the JSON form of 14.3, marked by @severity@ (14.2).
advisoryJson :: Advisory -> A.Value
advisoryJson a =
  A.object $
    [ ("code", A.String (advisoryText (advCode a))),
      ("severity", "warning"),
      ("stage", "static"),
      ("message", A.String (advMessage a))
    ]
      <> case advSpan a of
        Span (Position file l c) _ ->
          [ ( "location",
              A.object
                [ ("file", A.String (T.pack file)),
                  ("line", A.Number (fromIntegral l)),
                  ("column", A.Number (fromIntegral c))
                ]
            )
          ]
        NoSpan -> []

-- | @lask cmd@ (spec 11.8): run a declared command in its declared
-- environment, as an argument vector rather than through a shell.
cmdCmd :: CmdOpts -> IO ()
cmdCmd cmdOpts
  | cmdShowHelp cmdOpts = cmdCmdHelp (cmdCommon cmdOpts)
  | otherwise = do
      let opts = cmdCommon cmdOpts
      compiled <- compileOrExit opts
      let core = compiledCore compiled
          table = Map.findWithDefault Map.empty (cpEntry core) (cpCommands core)
      case cmdName cmdOpts of
        Nothing -> usageError opts "no command given; try 'lask cmd --help'"
        Just name -> case Map.lookup name table of
          Nothing ->
            usageErrorSuggesting
              opts
              ("'" <> name <> "' is not a command of this module; try 'lask cmd --help'")
              (suggest name (Map.keys table))
          Just envCore -> do
            -- The word runs where its declaration says, which the
            -- constraint of the module declaring it covers (spec 5).
            let declaring = case coreSpan envCore of
                  Span (Position f _ _) _ -> f
                  NoSpan -> cpEntry core
                cons = snd (withinConstraints (compiledProgram compiled))
            skipStatic <- skipStaticWithin
            case if skipStatic then [] else checkCommandEnv cons core declaring name envCore of
              [] -> pure ()
              ds -> do
                TIO.hPutStrLn stderr (renderDiagsLines (optLogJson opts) ds)
                exitWith (ExitFailure 1)
            trace@(traceId, _) <- resolveTrace opts
            rt <- newRuntime
            images <- lockedImages core
            img <- commandImage core envCore
            case img of
              Just (key, _)
                | Just False <- Map.lookup name . liCommands =<< Map.lookup key images ->
                    failureExit rt opts traceId (ioFailure EIoCommandMissing (missingMessage [(name, key)]))
              _ -> pure ()
            secrets <- newSecretResolver
            envValue <- evalCommandEnv rt (readEnvVar (runtimeSecrets rt) secrets) core envCore >>= either (failureExit rt opts traceId) pure
            writeErr <- newLineWriter stderr
            flip finally (endRuntime rt) . withObservation (cmdObs cmdOpts) opts trace writeErr "cmd" (SubjectCommand name) (cpEntry core) $ \ob -> do
              let sink =
                    obCommandLog ob $
                      if optLogJson opts then jsonCommandLog traceId writeErr else textCommandLog writeErr
              pins <- loadPins core
              backend <- resolveBackend
              -- What the word runs is held to the module constraint at
              -- run time as well (spec 10.11).
              let guard = guardWith (boundsOf cons (declaring, "")) (Just ("command \"" <> name <> "\"")) noGuard
              r <- runDeclaredCommand rt backend pins (cpBaseDir core) sink (optLogJson opts) guard envValue name (cmdArgs cmdOpts)
                `catch` \(WithinMissed lf) -> pure (Left lf)
              case r of
                -- Failures before the program starts keep the existing
                -- classification (spec 11.8); the program's own exit code
                -- passes through verbatim.
                Left failure -> failureExitReporting (obDiagnostic ob) rt opts traceId failure
                Right 0 -> exitSuccess
                Right code -> exitWith (ExitFailure code)

-- | The diagnostic of declared programs their images lack (spec ch. 5).
missingMessage :: [(Text, Text)] -> Text
missingMessage missing =
  T.intercalate "; " ["'" <> w <> "' is declared on " <> T.drop 1 img <> ", which does not provide it" | (w, img) <- missing]
    <> " (as lask sync found); correct the command declaration or its image, then run lask sync"

-- | @lask cmd --help@: the option help, then every command word of
-- the entry module with the state of the image it needs, as @lask run
-- --help@ lists its functions (spec 11.6, 11.8). The option help is
-- always printed; a module that does not compile only loses the list.
cmdCmdHelp :: CommonOpts -> IO ()
cmdCmdHelp opts = do
  putStrLn cmdOptionsHelp
  r <- compileFile (optModule opts)
  case r of
    Left ds -> TIO.hPutStrLn stderr (renderDiagsLines (optLogJson opts) ds)
    Right compiled -> do
      let core = compiledCore compiled
          table = Map.findWithDefault Map.empty (cpEntry core) (cpCommands core)
      rows <- commandRows core table
      case (outputJson opts, rows) of
        (True, _) -> TIO.putStrLn (jsonOut opts (commandRowsJson rows))
        (False, []) -> pure ()
        (False, _) ->
          TIO.putStrLn . T.intercalate "\n" $
            ("\nCommands in " <> T.pack (optModule opts) <> ":")
              : map ("  " <>) (commandRowsText rows)
  exitSuccess

-- | A command's name, the kind and target of its environment, and
-- whether that image is present (spec 11.8).
type CommandRow = (Text, Text, Text, Bool)

commandRowsJson :: [CommandRow] -> Text
commandRowsJson rows =
  TE.decodeUtf8 . BL.toStrict . A.encode $
    [ A.object
        [ (AK.fromText "name", A.String name),
          (AK.fromText "kind", A.String kind),
          (AK.fromText "target", A.String target),
          (AK.fromText "present", A.Bool present)
        ]
    | (name, kind, target, present) <- rows
    ]

-- | The text form writes an environment as @run --help@ and @envs list@
-- do (11.4, 11.6), its head and its kind, @#golang:1.25  registry@;
-- the JSON form keeps the kind and target of the resolved environment.
commandRowsText :: [CommandRow] -> [Text]
commandRowsText rows =
  map
    T.stripEnd
    (columns [[name, envHead, label, if present then "" else "MISSING (lask sync)"] | (name, envHead, label, present) <- map asHead rows])
  where
    asHead (name, kind, target, present) = case kind of
      "local" -> (name, "#local", "local", present)
      "docker"
        | Just path <- T.stripPrefix "recipe " target -> (name, "#" <> path, "recipe", present)
        | otherwise -> (name, "#" <> target, "registry", present)
      _ -> (name, target, kind, present)
    columns cells = map (T.concat . zipWith pad [0 :: Int ..]) cells
      where
        width i = maximum (0 : [T.length c | r <- cells, (j, c) <- zip [0 ..] r, j == i])
        pad i c = c <> T.replicate (width i - T.length c + 2) " "

-- | No network access and no build (spec 11.8). An environment that
-- cannot be evaluated is a row with the failure rather than the end of
-- the list.
commandRows :: CoreProgram -> Map.Map Text Core -> IO [CommandRow]
commandRows core table = do
  pins <- loadPins core
  backend <- resolveBackend
  mapM (row backend pins) (Map.toList table)
  where
    row backend pins (name, envCore) = do
      rt <- newRuntime
      r <- evalCommandEnv rt readEnvVarUnresolved core envCore
      case r >>= resolveEnv of
        Left lf -> pure (name, "?", "<" <> failureMessage lf <> ">", False)
        Right resolved -> do
          present <- imagePresent backend pins (cpBaseDir core) resolved
          let (kind, target) = describeResolved resolved
          pure (name, kind, target, present)

    describeResolved resolved = case resolved of
      ResolvedLocal -> ("local", "local")
      ResolvedDocker image _ -> ("docker", image)
      ResolvedRecipe r _ -> ("docker", "recipe " <> recipeSource (rcDockerfile r))
      -- A command declaration cannot start a container (spec ch. 5);
      -- were one given a session, it would run in its image.
      ResolvedSession _ origin -> describeResolved origin

-- | Whether the image a command needs is on the target daemon. No
-- network access and no build (spec 11.8, 10.3).
imagePresent :: ContainerBackend -> ImagePins -> FilePath -> ResolvedEnv -> IO Bool
imagePresent backend pins baseDir resolved = case resolved of
  ResolvedLocal -> pure True
  ResolvedDocker ref _ -> either (const False) (const True) <$> resolveRegistry backend pins ref
  ResolvedRecipe r _ -> do
    tagE <- recipeTag baseDir r
    either (const (pure False)) (imageExists backend) tagE
  ResolvedSession _ origin -> imagePresent backend pins baseDir origin

