{-# LANGUAGE OverloadedStrings #-}

-- | Module loading (spec chapter 5): resolves the import graph from
-- an entry module, requiring it to be a DAG (@E-MODULE-CYCLE@) —
-- including across external dependencies.
--
-- Import paths starting with @./@ or @..\/@ are local imports,
-- resolved relative to the directory of the importing module. Any
-- other path is an external import: its first segment must be a
-- dependency name declared in @lask.json@ and present in
-- the cache (@E-MODULE-UNRESOLVED@ otherwise). Module resolution
-- never accesses the network; fetching is done by @lask sync@.
module Language.Lask.Module.Loader
  ( Program (..),
    LoadedModule (..),
    ModuleReader,
    LoaderEnv (..),
    loadProgram,
    loadProgramWith,
    loadProgramEnv,
    loadProgramEnvIn,
    defaultLoaderEnv,
    defaultLoaderEnvIn,
    projectDirOf,
    fileReader,
    collapseDots,
  )
where

import Control.Concurrent.Async (Async, async, cancel, wait)
import Control.Exception (IOException, evaluate, finally, try)
import Control.Monad (forM_, unless)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Deps.Cache (cacheDirFor, cachePathFor, holdsPinned)
import Language.Lask.Deps.File
import Language.Lask.Deps.Lock (LockFile (..), childPath, defaultLockFileName, loadLockFile, lockDisagreement, lookupHash)
import Language.Lask.Diagnostic (Diagnostic (..), mkDiagnostic, withNote)
import Language.Lask.ErrorCode (ErrorCode (EModuleCycle, EModuleDeepImport, EModuleLockStale, EModuleUnresolved, ENameUndefined), Stage (StageStatic))
import Language.Lask.Span (Span (NoSpan))
import Language.Lask.Utils (readSourceFile)
import Language.Lask.Syntax.AST
import Language.Lask.Syntax.Parser (parseModuleWithComments)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath (joinPath, normalise, splitDirectories, takeDirectory, (</>))

-- | A module's source as read, and its parse when it was read.
type Fetched = (Either Text Text, Maybe (Either [Diagnostic] (Module, [Span])))

-- | How to read module sources; injectable for hermetic tests.
type ModuleReader = FilePath -> IO (Either Text Text)

-- | All external capabilities of the loader, injectable for tests.
data LoaderEnv = LoaderEnv
  { leReader :: ModuleReader,
    -- | Parse a module's source, with the spans of its comments; the
    -- language server keeps the result of a source it has parsed before.
    leParse :: FilePath -> Text -> IO (Either [Diagnostic] (Module, [Span])),
    -- | Load the dependency definition file of a tree root directory.
    leLoadDeps :: FilePath -> IO (Either Diagnostic (Maybe DepsFile)),
    -- | The lock file of the project (spec chapter 5). Resolution
    -- requires it to cover every declared dependency.
    leLoadLock :: FilePath -> IO (Either Diagnostic (Maybe LockFile)),
    leCacheDir :: FilePath,
    -- | The content hash the lock pins for a dependency path.
    leLockedHash :: Text -> Maybe Text,
    -- | Existence check for cache entries (files and directories).
    leExists :: FilePath -> IO Bool,
    -- | Whether a cache entry holds the content of the hash, given
    -- whether it is a single file.
    leHolds :: FilePath -> Text -> Bool -> IO Bool
  }

-- | The per-module resolution context: the module's directory (for
-- local imports) and its dependency scope — the definition file of
-- the tree the module belongs to (spec chapter 5: transitive
-- dependencies resolve independently per dependency).
data ModCtx = ModCtx
  { mcDir :: FilePath,
    mcDeps :: Maybe DepsFile,
    -- | The dependency path of the tree this module belongs to (spec
    -- chapter 5): empty for the root project, @kit@ for a direct
    -- dependency, @kit>notify@ for one reached through it. The lock
    -- file is keyed by it.
    mcPath :: Text,
    -- | The root of the dependency the module belongs to; 'Nothing'
    -- in the root project. A local import may not leave it.
    mcRoot :: Maybe FilePath
  }

data Program = Program
  { progEntry :: FilePath,
    progBaseDir :: FilePath,
    -- | Where the project's dependencies are cached: @.lask/deps@ under
    -- the base directory, unless @LASK_CACHE_DIR@ moved it.
    progCacheDir :: FilePath,
    progModules :: Map FilePath LoadedModule,
    -- | Topological order, dependencies first; entry module last.
    progOrder :: [FilePath],
    -- | The root project file, when there is one. Only the root's is
    -- kept: what a dependency's own project file says about
    -- confirmation does not apply to whoever imports it (spec 5).
    progProject :: Maybe DepsFile
  }
  deriving (Show)

data LoadedModule = LoadedModule
  { lmPath :: FilePath,
    lmModule :: Module,
    -- | The text the module was parsed from, for what reads its
    -- comments (spec 3.1).
    lmSource :: Text,
    -- | The spans of the comments in 'lmSource', in order, as the
    -- lexer found them while the module was parsed: what reads
    -- documentation comments (spec 3.1) need not lex it again.
    lmComments :: [Span],
    -- | Import path -> resolved module key, in declaration order.
    lmImportKeys :: Map Text FilePath
  }
  deriving (Show)

fileReader :: ModuleReader
fileReader path = do
  r <- try (readSourceFile path)
  pure $ case r of
    Left e -> Left (T.pack (show (e :: IOException)))
    Right src -> Right src

-- | The entry path determines the project's base directory, and with
-- it the per-project dependency cache.
defaultLoaderEnv :: ModuleReader -> FilePath -> IO LoaderEnv
defaultLoaderEnv reader entryPath = defaultLoaderEnvIn reader (takeDirectory entryPath)

-- | 'defaultLoaderEnv' for a project whose base directory is given
-- rather than read from the entry module's path.
defaultLoaderEnvIn :: ModuleReader -> FilePath -> IO LoaderEnv
defaultLoaderEnvIn reader baseDir = do
  cacheDir <- cacheDirFor baseDir
  -- The content hash that pins each dependency comes from the lock
  -- file (spec chapter 5); the project file records intent only.
  lock <- either (const Nothing) id <$> loadLockFile (baseDir </> defaultLockFileName)
  -- Each entry is hashed once per load, however many modules import it.
  verified <- newIORef Map.empty
  let holds path hash single = do
        known <- Map.lookup (path, hash) <$> readIORef verified
        case known of
          Just ok -> pure ok
          Nothing -> do
            ok <- holdsPinned path hash single
            atomicModifyIORef' verified (\m -> (Map.insert (path, hash) ok m, ()))
            pure ok
  pure
    LoaderEnv
      { leReader = reader,
        leParse = \p src -> pure (parseModuleWithComments p src),
        leLoadDeps = \dir -> loadDepsFile (dir </> defaultDepsFileName),
        leLoadLock = \dir -> loadLockFile (dir </> defaultLockFileName),
        leCacheDir = cacheDir,
        leLockedHash = \p -> lock >>= flip lookupHash p,
        leExists = \p -> (||) <$> doesFileExist p <*> doesDirectoryExist p,
        leHolds = holds
      }

-- | The project a module belongs to, for a module checked on its own
-- (spec 11.13): the nearest directory at or above the module's that
-- holds a @main.lask@ or a project file, or the module's own when none
-- does.
projectDirOf :: FilePath -> IO FilePath
projectDirOf path = go (takeDirectory (collapseDots (normalise path)))
  where
    go dir = do
      found <- or <$> mapM (doesFileExist . (dir </>)) ["main.lask", defaultDepsFileName]
      let up = takeDirectory dir
      if found
        then pure dir
        else
          if up == dir
            then pure (takeDirectory (collapseDots (normalise path)))
            else go up

loadProgram :: FilePath -> IO (Either [Diagnostic] Program)
loadProgram = loadProgramWith fileReader

loadProgramWith :: ModuleReader -> FilePath -> IO (Either [Diagnostic] Program)
loadProgramWith reader entryPath = do
  env <- defaultLoaderEnv reader entryPath
  loadProgramEnv env entryPath

loadProgramEnv :: LoaderEnv -> FilePath -> IO (Either [Diagnostic] Program)
loadProgramEnv env entryPath = loadProgramEnvIn env (takeDirectory (collapseDots (normalise entryPath))) entryPath

-- | 'loadProgramEnv' with the base directory given: the project file,
-- the lock and the cache are those of that directory, while the entry
-- module's own imports are relative to its own (spec 11.13).
loadProgramEnvIn :: LoaderEnv -> FilePath -> FilePath -> IO (Either [Diagnostic] Program)
loadProgramEnvIn env baseDirIn entryPath = do
  let entry = collapseDots (normalise entryPath)
      baseDir = collapseDots (normalise baseDirIn)
  lockE <- leLoadLock env baseDir
  rootDepsE <- leLoadDeps env baseDir
  case (rootDepsE, lockE) of
    (Left d, _) -> pure (Left [d])
    (_, Left d) -> pure (Left [d])
    (Right rootDeps, Right lock) -> case lockGap rootDeps lock of
      Just d -> pure (Left [d])
      Nothing -> do
        started <- newIORef Map.empty
        result <-
          go started (ModCtx (takeDirectory entry) rootDeps "" Nothing) NoSpan [] Map.empty [] entry
            -- What was started for a module the load did not reach,
            -- once an error ended it, is not waited for.
            `finally` (readIORef started >>= mapM_ cancel)
        pure $ case result of
          Left ds -> Left ds
          Right (mods, order) ->
            Right
              Program
                { progEntry = entry,
                  progBaseDir = baseDir,
                  progCacheDir = leCacheDir env,
                  progModules = mods,
                  progOrder = reverse order,
                  progProject = rootDeps
                }
  where
    -- Every declared dependency must be covered by the lock file
    -- (spec chapter 5); resolution never falls back to resolving one.
    lockGap rootDeps lock = case rootDeps of
      Nothing -> Nothing
      Just df ->
        let covered = maybe Map.empty lockModules lock
            missing = [n | n <- Map.keys (depsEntries df), not (Map.member n covered)]
            -- The lock must agree with the project file, not merely
            -- cover it (spec chapter 5): a source or a reference edited
            -- in place leaves the pinned content behind.
            disagreeing =
              [ (n, why)
              | (n, e) <- Map.toList (depsEntries df),
                Just locked <- [Map.lookup n covered],
                Just why <- [lockDisagreement e locked]
              ]
         in case (lock, missing, disagreeing) of
              (Nothing, (_ : _), _) ->
                Just . stale $ "no lock file; run 'lask sync'"
              (_, (n : _), _) ->
                Just . stale $
                  "the lock file does not cover dependency '" <> n <> "'; run 'lask sync'"
              (_, _, ((n, why) : _)) ->
                Just . stale $
                  "the lock file disagrees with " <> T.pack defaultDepsFileName
                    <> " for dependency '" <> n <> "' (" <> why <> "); run 'lask sync'"
              _ -> Nothing

    stale = mkDiagnostic EModuleLockStale StageStatic NoSpan

    -- DFS with an explicit visiting stack for cycle detection.
    -- The accumulated order is reversed topological order. The span is
    -- that of the import being followed, where a module that closes a
    -- cycle or cannot be loaded is reported (14.3); the entry has none.
    go ::
      IORef (Map FilePath (Async Fetched)) ->
      ModCtx ->
      Span ->
      [FilePath] ->
      Map FilePath LoadedModule ->
      [FilePath] ->
      FilePath ->
      IO (Either [Diagnostic] (Map FilePath LoadedModule, [FilePath]))
    go started ctx at visiting done order path
      | path `Map.member` done = pure (Right (done, order))
      | path `elem` visiting =
          pure . Left . pure $
            withNote
              (T.pack ("cycle: " <> showCycle path visiting))
              (mkDiagnostic EModuleCycle StageStatic at "circular module import")
      | otherwise = do
          (srcOrErr, parsedNow) <- fetched started path
          case srcOrErr of
            Left err ->
              pure . Left . pure $
                withNote err $
                  mkDiagnostic
                    ENameUndefined
                    StageStatic
                    at
                    (T.pack ("cannot load module: " <> path))
            Right src -> do
              parsed <- maybe (leParse env path src) pure parsedNow
              case parsed of
                Left ds -> pure (Left ds)
                Right (m, comments) -> do
                  let importPaths = [(p, sp) | Decl sp f <- moduleDecls m, p <- declImportPath f]
                  resolvedE <- resolveAll ctx importPaths
                  case resolvedE of
                    Left d -> pure (Left [d])
                    Right resolved -> do
                      prefetch started [k | (_, k, _, _) <- resolved, not (k `Map.member` done)]
                      loadAll started (path : visiting) done order resolved >>= \r -> pure $ do
                        (done', order') <- r
                        let lm =
                              LoadedModule
                                { lmPath = path,
                                  lmModule = m,
                                  lmSource = src,
                                  lmComments = comments,
                                  lmImportKeys = Map.fromList [(p, k) | (p, k, _, _) <- resolved]
                                }
                        pure (Map.insert path lm done', path : order')

    resolveAll _ [] = pure (Right [])
    resolveAll ctx ((p, sp) : rest) = do
      r <- resolveImport env ctx p
      case r of
        -- Resolution knows the path, not where it is written.
        Left d -> pure (Left (if diagSpan d == NoSpan then d {diagSpan = sp} else d))
        Right (key, childCtx) -> fmap ((p, key, childCtx, sp) :) <$> resolveAll ctx rest

    loadAll _ _ done order [] = pure (Right (done, order))
    loadAll started visiting done order ((_, key, childCtx, sp) : rest) = do
      r <- go started childCtx sp visiting done order key
      case r of
        Left ds -> pure (Left ds)
        Right (done', order') -> loadAll started visiting done' order' rest

    -- The modules a module imports are read and parsed side by side
    -- once its imports are resolved, while the walk goes on in order:
    -- parsing is most of what a load takes, and the modules do not
    -- depend on one another for it. What the walk then finds, and the
    -- order it reports it in, are as without.
    prefetch started keys = forM_ keys $ \k -> do
      known <- Map.member k <$> readIORef started
      unless known $ do
        a <- async (fetch k)
        modifyIORef' started (Map.insert k a)

    fetched started path = do
      known <- Map.lookup path <$> readIORef started
      maybe (fetch path) wait known

    fetch path = do
      srcOrErr <- leReader env path
      case srcOrErr of
        Left _ -> pure (srcOrErr, Nothing)
        Right src -> do
          parsed <- evaluate =<< leParse env path src
          pure (srcOrErr, Just parsed)

    -- The modules from the first visit of @path@ back to it, in the
    -- order they import one another. @visiting@ is the stack of the
    -- modules being loaded, innermost first.
    showCycle path visiting =
      let chain = path : reverse (takeWhile (/= path) visiting) <> [path]
       in foldr1 (\a b -> a <> " -> " <> b) chain

-- | Resolve one import path (spec chapter 5): local (@./@\/@..\/@)
-- relative to the importing module's directory, keeping the same
-- dependency scope; otherwise external, against the importer's
-- dependency definition file and the cache.
resolveImport :: LoaderEnv -> ModCtx -> Text -> IO (Either Diagnostic (FilePath, ModCtx))
resolveImport env ctx pathText
  | isLocal = do
      let file = collapseDots (normalise (mcDir ctx </> T.unpack pathText))
      pure $ case mcRoot ctx of
        -- A dependency reaches only its own files: its hash covers
        -- nothing else (spec chapter 5).
        Just root
          | not (splitDirectories root `isPrefixOf` splitDirectories (takeDirectory file)) ->
              Left . unresolved $
                "'" <> pathText <> "' leaves dependency '" <> mcPath ctx <> "'; a dependency may import only its own files"
        _ -> Right (file, ctx {mcDir = takeDirectory file})
  | otherwise = do
      let (depName, rest) = T.breakOn "/" pathText
      case mcDeps ctx >>= Map.lookup depName . depsEntries of
        Nothing ->
          pure . Left . unresolved $
            "undeclared dependency: '" <> depName <> "' (declare it in " <> T.pack defaultDepsFileName <> ")"
        Just entry -> case leLockedHash env (childPath (mcPath ctx) depName) of
          -- The hash that pins a dependency lives in the lock file, not
          -- in the project file (spec chapter 5).
          Nothing ->
            pure . Left . stale $
              "the lock file does not pin dependency '"
                <> childPath (mcPath ctx) depName
                <> "'; run 'lask sync'"
          Just hash -> do
            let single = entryIsSingleFile entry
                base = cachePathFor (leCacheDir env) hash single
            present <- leExists env base
            intact <- if present then leHolds env base hash single else pure False
            if not present
              then
                pure . Left . unresolved $
                  "dependency '" <> depName <> "' is not in the cache; run 'lask sync'"
              else
                if not intact
                  then
                    pure . Left . unresolved $
                      "dependency '" <> depName <> "': the cache does not hold the content the lock pins ("
                        <> hash
                        <> "); run 'lask sync'"
                  else
                    if single
                      then
                        if T.null rest
                          then pure (Right (base, ModCtx (takeDirectory base) Nothing depPath (Just base)))
                          else
                            pure . Left . unresolved $
                              "dependency '" <> depName <> "' is a single file and has no submodules"
                      else
                        -- Only the entry module of a tree is reachable from
                        -- outside it (spec 5): a public API spanning several
                        -- files is re-exported from main.lask.
                        if not (T.null rest)
                          then
                            pure . Left . deepImport $
                              "'" <> pathText <> "' names a path inside dependency '"
                                <> depName
                                <> "'; only its entry module is importable"
                          else do
                            let file = collapseDots (normalise (base </> "main.lask"))
                            fileOk <- leExists env file
                            if not fileOk
                              then
                                pure . Left . unresolved $
                                  "dependency '" <> depName <> "' has no main.lask"
                              else do
                                treeDepsE <- leLoadDeps env base
                                case treeDepsE of
                                  Left d -> pure (Left d)
                                  Right treeDeps ->
                                    pure (Right (file, ModCtx (takeDirectory file) treeDeps depPath (Just (collapseDots (normalise base)))))
  where
    depPath = childPath (mcPath ctx) (fst (T.breakOn "/" pathText))
    isLocal = "./" `T.isPrefixOf` pathText || "../" `T.isPrefixOf` pathText
    unresolved = mkDiagnostic EModuleUnresolved StageStatic NoSpan
    deepImport = mkDiagnostic EModuleDeepImport StageStatic NoSpan
    stale = mkDiagnostic EModuleLockStale StageStatic NoSpan

-- | Collapse @.@ and @..@ segments so module identities are stable
-- for cycle detection and caching.
collapseDots :: FilePath -> FilePath
collapseDots p =
  let segs = splitDirectories p
      step acc s
        | s == "." = acc
        | s == "..",
          (t : rest) <- acc,
          t /= "..",
          t /= "/",
          t /= "." =
            rest
        | otherwise = s : acc
      collapsed = reverse (foldl step [] segs)
   in case collapsed of
        [] -> "."
        _ -> joinPath collapsed

declImportPath :: DeclF -> [Text]
declImportPath (DImportNamed _ p) = [p]
declImportPath (DImportNamespace _ p) = [p]
declImportPath (DExportFrom _ p) = [p]
declImportPath (DExportNamespace _ p) = [p]
declImportPath (DImportCommands _ p) = [p]
declImportPath (DExportCommandsFrom _ p) = [p]
declImportPath _ = []
