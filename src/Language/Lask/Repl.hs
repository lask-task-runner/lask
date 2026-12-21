{-# LANGUAGE OverloadedStrings #-}

-- | Interactive session (spec 11.9).
--
-- Each input line is a session command (@:reload@, @:quit@), a
-- top-level declaration (accumulated for the rest of the session) or
-- an expression (evaluated and printed). The whole session source is
-- recompiled per input through the same pipeline as @run@\/@eval@, so
-- static errors are reported the same way. @stdin@ is not provided
-- in the REPL (spec 9.3): a reference typed at the prompt is an
-- undefined name, while one in the module, or in a module it imports,
-- still compiles, and reads the empty string.
module Language.Lask.Repl
  ( runRepl,
    Session (..),
    sessionSource,
    Input (..),
    classifyInput,
    ReloadFailure (..),
    reloadSession,
  )
where

import Control.Exception (catch, finally, try)
import qualified Data.Map.Strict as Map
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Language.Lask (Compiled (..), compileWith)
import Language.Lask.Core.AST (Core (..), CoreF (..), VarRef (..), coreChildren)
import Language.Lask.Diagnostic (Diagnostic (..), mkDiagnostic, withNote)
import Language.Lask.Elaborate (CoreDecl (..), CoreProgram (..))
import Language.Lask.ErrorCode (ErrorCode (ENameUndefined), Stage (StageStatic))
import Language.Lask.Span (Position (..), Span (..))
import Language.Lask.Module.Loader (fileReader)
import Language.Lask.Obs.CommandLog (newLineWriter, textCommandLog)
import Language.Lask.Builtins.Impl (RtHooks (..))
import Language.Lask.Runtime.Guard (WithinMissed (..), noGuard)
import Language.Lask.Core.Access (boundsTable, withinConstraints)
import Language.Lask.SecretStore.Resolve (newSecretResolver, readEnvVar)
import Language.Lask.Obs.ExecLog (textLogSink)
import Language.Lask.Deps.Lock (LockFile (..), defaultLockFileName, loadLockFile)
import Language.Lask.Runtime.Container (resolveBackend)
import Language.Lask.Runtime.Environment (mkCommandRunner, mkFileRunner, mkSessionOpener)
import Language.Lask.Runtime.Image (lockPins, unlockedPins)
import Language.Lask.Runtime.AsyncTrack (noAsyncTracker)
import Language.Lask.Runtime.Eval (RtCtx (..), mkRtCtx, topValue)
import Language.Lask.Runtime.Context (Runtime (..), endRuntime, newRuntime)
import Language.Lask.Runtime.Secrets (maskFailure)
import Language.Lask.Runtime.Value
import Language.Lask.Serialize (encodeValue, failureMessage)
import Language.Lask.Syntax.Parser (parseExpr)
import Language.Lask.Utils (Pretty (pretty))
import System.Console.Haskeline
import System.Directory (doesFileExist)
import System.FilePath (equalFilePath, normalise, takeDirectory, takeFileName, (</>))
import System.IO (stderr)

-- | The synthetic binding used to evaluate expression inputs.
resultName :: Text
resultName = "repl_result__"

-- | The module text as last loaded from disk, and the declarations
-- typed at the prompt since, oldest first. They are kept apart so
-- that @:reload@ can replace the one and re-apply the other.
data Session = Session
  { sessionBase :: Text,
    sessionDecls :: [Text]
  }
  deriving (Eq, Show)

-- | The entry module's text as the session compiles it.
sessionSource :: Session -> Text
sessionSource (Session base decls) = base <> T.concat ["\n" <> d <> "\n" | d <- decls]

-- | One line of input, classified.
data Input
  = InputBlank
  | InputQuit
  | InputReload
  | InputHelp
  | -- | A known command given arguments it does not take.
    InputBadArgs Text
  | InputUnknownCommand Text
  | -- | A declaration or an expression.
    InputCode Text
  deriving (Eq, Show)

-- | Anything starting with @:@ is a session command; no declaration
-- or expression does.
classifyInput :: Text -> Input
classifyInput raw = case T.uncons trimmed of
  Nothing -> InputBlank
  Just (':', rest) ->
    let (name, args) = T.break (== ' ') rest
        noArgs i
          | T.null (T.strip args) = i
          | otherwise = InputBadArgs (":" <> name)
     in case name of
          _ | name `elem` ["q", "quit", "exit"] -> noArgs InputQuit
          _ | name `elem` ["r", "reload"] -> noArgs InputReload
          _ | name `elem` ["h", "help", "?"] -> noArgs InputHelp
          _ -> InputUnknownCommand (":" <> name)
  Just _ -> InputCode trimmed
  where
    trimmed = T.strip raw

data ReloadFailure
  = ReloadMissing
  | -- | The module does not compile on its own.
    ReloadInvalid [Diagnostic]
  | -- | The module compiles, but this declaration typed at the prompt
    -- no longer compiles on top of it.
    ReloadConflict Text [Diagnostic]

-- | Read the module again and re-apply the session's declarations on
-- top of it, in the order they were typed. Declarations are compiled,
-- not evaluated, and expressions are not replayed, so a reload runs
-- nothing. A reload is all or nothing: on any failure, including a
-- declaration that no longer compiles, the caller keeps the old
-- session.
reloadSession :: FilePath -> Session -> IO (Either ReloadFailure Session)
reloadSession modulePath old = do
  exists <- doesFileExist modulePath
  if not exists
    then pure (Left ReloadMissing)
    else do
      base <- TIO.readFile modulePath
      r <- compileSession modulePath base base
      case r of
        Left ds -> pure (Left (ReloadInvalid ds))
        Right _ -> reapply (Session base []) (sessionDecls old)
  where
    -- One at a time, so that a failure names the declaration.
    reapply s [] = pure (Right s)
    reapply s (d : ds) = do
      let s' = s {sessionDecls = sessionDecls s <> [d]}
      r <- compileSession modulePath (sessionBase s') (sessionSource s')
      case r of
        Left diags -> pure (Left (ReloadConflict d diags))
        Right _ -> reapply s' ds

runRepl :: FilePath -> IO ()
runRepl modulePath = do
  exists <- doesFileExist modulePath
  baseSource <-
    if exists
      then TIO.readFile modulePath
      else pure ""
  putStrLn "lask repl — :help for help, :reload to reload, :quit to exit"
  -- Without a module the session is the built-ins and what is typed
  -- (spec 11.9); writing the file and reloading brings it in.
  unless exists $
    putStrLn ("No " <> takeFileName modulePath <> " here: starting from an empty module; :reload reads it once it exists.")
  -- One run for the whole session, so a secret a line registered stays
  -- masked in the lines after it (spec 12.8).
  rt <- newRuntime
  runInputT defaultSettings (loop rt modulePath (Session baseSource [])) `finally` endRuntime rt

loop :: Runtime -> FilePath -> Session -> InputT IO ()
loop rt modulePath session = do
  minput <- getInputLine "lask> "
  case classifyInput . T.pack <$> minput of
    Nothing -> pure ()
    Just InputQuit -> pure ()
    Just InputBlank -> loop rt modulePath session
    Just (InputBadArgs name) -> do
      outputStrLn ("error: " <> T.unpack name <> " takes no arguments")
      loop rt modulePath session
    Just (InputUnknownCommand name) -> do
      outputStrLn ("error: unknown command '" <> T.unpack name <> "'; :help lists the commands")
      loop rt modulePath session
    Just InputHelp -> do
      mapM_ outputStrLn helpLines
      loop rt modulePath session
    Just InputReload -> do
      r <- liftIO (reloadSession modulePath session)
      case r of
        Left ReloadMissing -> do
          outputStrLn ("error: " <> modulePath <> " not found; the previous session is kept.")
          loop rt modulePath session
        Left (ReloadInvalid ds) -> do
          mapM_ (outputStrLn . pretty) ds
          outputStrLn "reload failed; the previous session is kept."
          loop rt modulePath session
        Left (ReloadConflict d ds) -> do
          mapM_ (outputStrLn . pretty . typedAt modulePath (typedChunks (sessionWith d) Nothing)) ds
          outputStrLn ("reload failed: the REPL declaration '" <> T.unpack d <> "' no longer compiles; the previous session is kept.")
          loop rt modulePath session
        Right session' -> do
          outputStrLn ("Ok, reloaded " <> takeFileName modulePath <> "." <> reappliedNote (length (sessionDecls session')))
          loop rt modulePath session'
    Just (InputCode code) -> case parseExpr "<repl>" code of
      Right _ -> do
        -- Expression: bind it to a synthetic name and evaluate. It is
        -- not kept, so a reload never runs it again.
        let source' = sessionSource session <> "\n" <> resultName <> " = " <> code <> "\n"
        r <- liftIO (evalSession rt modulePath (sessionBase session) source')
        case r of
          Left ds -> mapM_ (outputStrLn . pretty . typedAt modulePath (typedChunks session (Just code))) ds
          Right (Left lf) -> liftIO (maskFailure (runtimeSecrets rt) lf) >>= outputStrLn . renderFailure
          Right (Right v) -> case v of
            VVoid -> pure ()
            _ -> outputStrLn (T.unpack (encodeValue v))
        loop rt modulePath session
      Left _ -> do
        -- Declaration: accumulate it if the session still compiles.
        let session' = session {sessionDecls = sessionDecls session <> [code]}
        r <- liftIO (compileSession modulePath (sessionBase session') (sessionSource session'))
        case r of
          Left ds -> do
            mapM_ (outputStrLn . pretty . typedAt modulePath (typedChunks session' Nothing)) ds
            loop rt modulePath session
          Right _ -> loop rt modulePath session'
  where
    -- The session a conflicting declaration was re-applied in: the
    -- new base, and the declarations up to and including it.
    sessionWith d = case break (== d) (sessionDecls session) of
      (before, _) -> Session (sessionBase session) (before <> [d])
    reappliedNote 0 = ""
    reappliedNote 1 = " (1 REPL declaration re-applied)"
    reappliedNote n = " (" <> show n <> " REPL declarations re-applied)"

-- | Compile the module text @base@ followed by what was typed at the
-- prompt. A reference to @stdin@ in what was typed is refused: the
-- REPL does not bind it (spec 9.3).
compileSession :: FilePath -> Text -> Text -> IO (Either [Diagnostic] Compiled)
compileSession modulePath base source = do
  r <- compileWith reader modulePath
  pure $ case r of
    Right compiled
      | ds@(_ : _) <- typedStdin modulePath (length (T.lines base)) (compiledCore compiled) -> Left ds
    _ -> r
  where
    reader p
      | normalise p == normalise modulePath = pure (Right source)
      | otherwise = fileReader p

-- | An undefined-name diagnostic for each reference to @stdin@ in the
-- entry module past its first @baseLines@ lines, which are what was
-- typed at the prompt ('sessionSource').
typedStdin :: FilePath -> Int -> CoreProgram -> [Diagnostic]
typedStdin modulePath baseLines core =
  [ withNote "the REPL reads its input from stdin, and binds no stdin (spec 9.3)" $
      mkDiagnostic ENameUndefined StageStatic sp "undefined name: 'stdin'"
  | c <- roots,
    Core sp (CVar (BuiltinRef "stdin")) <- c : descendants c,
    typed sp
  ]
  where
    roots =
      map cdCore (Map.elems (cpDecls core))
        <> Map.elems (Map.findWithDefault Map.empty (cpEntry core) (cpCommands core))
    descendants c = let cs = coreChildren c in cs <> concatMap descendants cs
    typed (Span start _) = equalFilePath (normalise (fileName start)) (normalise modulePath) && line start > baseLines
    typed NoSpan = False

evalSession :: Runtime -> FilePath -> Text -> Text -> IO (Either [Diagnostic] (Either LaskFailure Value))
evalSession rt modulePath base source = do
  r <- compileSession modulePath base source
  case r of
    Left ds -> pure (Left ds)
    Right compiled -> do
      let core = compiledCore compiled
          baseDir = takeDirectory (normalise modulePath)
      writeErr <- newLineWriter stderr
      -- The REPL is not among the subcommands that may not pull (spec
      -- 10.3): a reference the lock pins runs as pinned, and any other
      -- as written, the daemon pulling it if it has to.
      lock <- either (const Nothing) id <$> loadLockFile (baseDir </> defaultLockFileName)
      let pins = unlockedPins (lockPins (maybe mempty lockImages lock))
      backend <- resolveBackend
      runner <- mkCommandRunner rt backend pins baseDir (textCommandLog writeErr)
      fileRunner <- mkFileRunner rt backend pins baseDir
      sessions <- mkSessionOpener rt backend pins baseDir
      secrets <- newSecretResolver
      ctx0 <- mkRtCtx rt core "" (RtHooks runner fileRunner sessions (textLogSink writeErr) noAsyncTracker (readEnvVar (runtimeSecrets rt) secrets) noGuard)
      -- Each use is held at run time to the constraints that cover it
      -- (spec 10.11), and one that is not within them ends the line.
      let cons = snd (withinConstraints (compiledProgram compiled))
          ctx = ctx0 {rtBounds = boundsTable cons core}
      result <- try (topValue ctx (cpEntry core, resultName)) `catch` \(WithinMissed lf) -> pure (Left lf)
      pure (Right result)

renderFailure :: LaskFailure -> String
renderFailure lf = "error: " <> T.unpack (failureMessage lf)

-- | What @:help@ prints.
helpLines :: [String]
helpLines =
  [ "Type an expression to evaluate it, or a declaration to add it to the session:",
    "  1 + 2",
    "  double(x: Number) = x * 2",
    "Names from the module are in scope, and the declarations typed here stay for the session.",
    "",
    "Commands:",
    "  :help, :h, :?   show this help",
    "  :reload, :r     read the module again and re-apply the declarations typed here",
    "  :quit, :q       leave (or Ctrl-D)"
  ]

-- | Where in the source the session compiles each thing typed at the
-- prompt starts: its first line, and how many columns of that line
-- the session put in front of it. The declarations come first, then
-- the expression being evaluated, if any, which follows
-- @repl_result__ = @.
typedChunks :: Session -> Maybe Text -> [(Int, Int)]
typedChunks session expr = go (lineCount (sessionBase session) + 1) (sessionDecls session)
  where
    -- Each declaration is preceded by a newline (sessionSource).
    go l (d : ds) = (l + 1, 0) : go (l + 2 + lineCount d) ds
    go l [] = case expr of
      Just _ -> [(l + 1, T.length resultName + 3)]
      Nothing -> []
    lineCount t = T.count "\n" t

-- | A diagnostic in what was typed at the prompt names the input, as
-- @<repl>:1:5@, rather than the line the session put it on in the
-- module, which is not in the file.
typedAt :: FilePath -> [(Int, Int)] -> Diagnostic -> Diagnostic
typedAt modulePath chunks d = d {diagSpan = move (diagSpan d)}
  where
    move sp@(Span a b)
      | Just (l0, shift) <- chunkOf a = Span (at l0 shift a) (at l0 shift b)
      | otherwise = sp
    move NoSpan = NoSpan
    chunkOf p
      | equalFilePath (normalise (fileName p)) (normalise modulePath),
        (c : _) <- reverse [ch | ch@(l0, _) <- chunks, l0 <= line p] =
          Just c
      | otherwise = Nothing
    at l0 shift p =
      let l = line p - l0 + 1
       in Position "<repl>" l (if l == 1 then max 1 (column p - shift) else column p)
