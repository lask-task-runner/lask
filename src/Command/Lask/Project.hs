{-# LANGUAGE OverloadedStrings #-}

-- | The project's dependencies and images (spec 11.4, 11.5, 11.7):
-- @lask sync@, @lask deps list | graph | add | rm@ and
-- @lask envs list@. Each lists what it is about in the same tables
-- (spec 11.3: the tables on stdout, progress and warnings on stderr).
module Command.Lask.Project
  ( cmdSync,
    cmdDepsAdd,
    cmdDepsList,
    cmdDepsGraph,
    cmdDepsRm,
    cmdEnvsList,
    cmdEnvsCommands,
    cmdEnvsFiles,
    cmdEnvsNetwork,
    cmdEnvsAccess,
    cmdEnvsSecrets,
  )
where

import Command.Lask.Common
import Command.Lask.DepUse (ImportSite (..), projectImports)
import Language.Lask.Core.Access (Carried (..), Covering (..), renderBound, Flow (..), OptVal (..), SVal (..), Secret (..), SecretKind (..), Target (..), UseKind (..), UseSite (..), Via (..), channelFlows, collectUseSites, coveringsOf, programMarksSecrets, secretFindings, targetAccess, targetParametric, withinConstraints)
import Command.Lask.Envs (CommandSite (..), HeadImage (..), HeadUse (..), Requirer (..), collectCommandSites, collectHeadUses)
import Command.Lask.Images
import Language.Lask.Runtime.Container (ContainerBackend (..), resolveBackend)
import Language.Lask.Runtime.Image (daemonReachable)
import Command.Lask.Options (CommonOpts (..), DepsAddSource (..))
import Command.Lask.Progress (finish, note, section, start, withProgress)
import Command.Lask.Table
import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Either (isRight)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Language.Lask (Compiled (..), compileFile, compileFileUnconstrained)
import Language.Lask.Deps.Cache (cacheDirFor, cachePathFor, holdsPinned)
import Language.Lask.Deps.Fetch (Pinned (..), latestGitTag, syncAll)
import Language.Lask.Deps.File
import Language.Lask.Deps.Lock
import Language.Lask.Access (AccessTable, Channel (..), Constraint (..), Finding (..), channelText, exposedChannel, Mode (..), NetClass (..), Volume (..), VolumeSource (..), accessScalar, accessTable, checkAccess, hostEquivalent, classifyNetwork, defaultBaseMount, modeText, netClassText, parseMode, parseVolume, volumeSourceText)
import Language.Lask.Diagnostic (Diagnostic (..), mkDiagnostic)
import Language.Lask.Core.AST (Core (..))
import Language.Lask.Elaborate (CommandUse (..), CoreProgram (..))
import Language.Lask.Lexer.Token (Spanned (..))
import Language.Lask.Runtime.Image (Recipe (..), recipeSource)
import Language.Lask.Span (Position (..), Span (..))
import Language.Lask.Syntax.AST (TextPart (..), exprSpan)
import Language.Lask.Syntax.CommandWords (Analysis (..), CommandWord (..), programWords)
import Language.Lask.ErrorCode
import System.Directory (doesDirectoryExist, doesFileExist, removeDirectoryRecursive, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.FilePath (makeRelative, takeDirectory, takeFileName, (</>))
import System.IO (stderr, stdout)

-- Paths ------------------------------------------------------------------------

data Paths = Paths
  { pBase :: FilePath,
    pDeps :: FilePath,
    pLock :: FilePath,
    pCache :: FilePath,
    -- | Whether the cache is the project's own (@.lask/deps@) rather
    -- than one @LASK_CACHE_DIR@ names, which other projects may share:
    -- only the project's own is cleaned of what it no longer needs.
    pOwnCache :: Bool
  }

projectPaths :: CommonOpts -> IO Paths
projectPaths opts = do
  let base = takeDirectory (optModule opts)
  cache <- cacheDirFor base
  override <- lookupEnv "LASK_CACHE_DIR"
  pure (Paths base (base </> defaultDepsFileName) (base </> defaultLockFileName) cache (maybe True null override))

loadDepsOrExit :: CommonOpts -> Paths -> IO (Maybe DepsFile)
loadDepsOrExit opts paths = do
  r <- loadDepsFile (pDeps paths)
  case r of
    Left d -> diagExit opts d 1
    Right m -> pure m

loadLockMaybe :: Paths -> IO (Maybe LockFile)
loadLockMaybe paths = either (const Nothing) id <$> loadLockFile (pLock paths)

diagExit :: CommonOpts -> Diagnostic -> Int -> IO a
diagExit opts d code = do
  TIO.hPutStrLn stderr (renderDiagsLines (optLogJson opts) [d])
  exitWith (ExitFailure code)

-- The lock ---------------------------------------------------------------------

-- | What the lock records for a dependency path.
lockedEntry :: Maybe LockFile -> Text -> Maybe LockEntry
lockedEntry lock path = Map.lookup path (maybe Map.empty lockModules lock)

-- | The module section of the lock, from a sync in which every entry
-- resolved.
lockedModules :: [(Text, DepEntry, Either Diagnostic Pinned)] -> Map.Map Text LockEntry
lockedModules results =
  Map.fromList
    [ (p, base {lkRev = pinRev pinned <|> lkRev base})
    | (p, e, Right pinned) <- results,
      let base = lockEntryOf e (pinHash pinned)
    ]

-- | The lock record of a declared entry (spec chapter 5). @requested@
-- keeps the reference that was written; @rev@ is filled in here only
-- when that reference is already a full commit SHA, and otherwise from
-- the commit the fetch checked out.
lockEntryOf :: DepEntry -> Text -> LockEntry
lockEntryOf (DepGit u r) h =
  LockEntry (Just u) Nothing (Just r) (if isFullSha r then Just r else Nothing) h
lockEntryOf (DepUrl u) h = LockEntry Nothing (Just u) Nothing Nothing h

isFullSha :: Text -> Bool
isFullSha r = T.length r == 40 && T.all (`elem` ("0123456789abcdef" :: String)) r

-- | A dependency and every path under it.
underPath :: Text -> Text -> Bool
underPath name path = path == name || (name <> ">") `T.isPrefixOf` path

-- How things are shown ---------------------------------------------------------

-- | The source of an entry: @git github.com/org/repo@, @url example.com/x.lask@.
sourceText :: DepEntry -> Text
sourceText e = case e of
  DepGit u _ -> "git " <> bare u
  DepUrl u -> "url " <> bare u

lockSourceText :: LockEntry -> Text
lockSourceText l = case (lkGit l, lkUrl l) of
  (Just u, _) -> "git " <> bare u
  (_, Just u) -> "url " <> bare u
  _ -> "—"

bare :: Text -> Text
bare u =
  let noScheme = maybe u snd (lookup True [(True, (s, rest)) | s <- ["https://", "http://", "file://"], Just rest <- [T.stripPrefix s u]])
   in fromMaybe noScheme (T.stripSuffix ".git" noScheme)

requestedOf :: DepEntry -> Text
requestedOf e = case e of
  DepGit _ r -> r
  DepUrl _ -> "—"

shortRev :: Maybe Text -> Text
shortRev = maybe "—" (T.take 7)

dash :: Maybe Text -> Text
dash = fromMaybe "—"

-- | Where a head is written, for the REQUIRED BY column: the module —
-- a file of the project by its path, a dependency by its name — the
-- declaration, and the parameter it is the default of.
requirerLabel :: Paths -> Maybe LockFile -> Requirer -> Text
requirerLabel paths lock rq = moduleLabel paths lock (rqModule rq) <> ": " <> rqWhat rq <> maybe "" (\k -> " (default --" <> k <> ")") (rqDefault rq)

-- | A module as a reader knows it: a file of the project by its path,
-- a dependency by its name.
moduleLabel :: Paths -> Maybe LockFile -> FilePath -> Text
moduleLabel paths lock modulePath = case [p | h <- hashes, Just p <- [Map.lookup h byHash]] of
  p : _ -> p
  [] -> T.pack (makeRelative (pBase paths) modulePath)
  where
    segments = T.splitOn "/" (T.pack modulePath)
    hashes = [s | s <- segments, "sha256-" `T.isPrefixOf` s]
    byHash = Map.fromList [(lkHash e, p) | (p, e) <- Map.toList (maybe Map.empty lockModules lock)]

-- | The REQUIRED BY cell: two places, and how many more.
requiredCell :: [Text] -> Text
requiredCell labels = case nub (sort labels) of
  ls | length ls > 2 -> T.intercalate ", " (take 2 ls) <> ", +" <> T.pack (show (length ls - 2)) <> " more"
  ls -> T.intercalate ", " ls

-- | The environment column of an image: its head, and the platforms
-- other than the daemon's own it is used with.
environmentLabel :: ImageRow -> Text
environmentLabel row = case irSource row of
  FromRegistry _ ps | any isJust ps -> irHead row <> " (" <> T.intercalate ", " (map (fromMaybe "native") ps) <> ")"
  -- A recipe built with no network is told apart from the one built
  -- with it, which is a different image (spec 10.3).
  FromRecipe r | rcNetwork r == Just "none" -> irHead row <> " (no network)"
  _ -> irHead row

printTable :: CommonOpts -> [Text] -> [[Cell]] -> IO ()
printTable opts header rows = do
  color <- colorFor (optNoColor opts) stdout
  mapM_ TIO.putStrLn (renderTable color header rows)

printJson :: CommonOpts -> A.Value -> IO ()
printJson opts = TIO.putStrLn . jsonOut opts . encodeJsonText

plural :: Int -> Text -> Text
plural n w = T.pack (show n) <> " " <> w <> (if n == 1 then "" else "s")

-- | Counts of each status, in the order first seen: @6 pulled, 2 present@.
tally :: [Text] -> Text
tally statuses =
  T.intercalate ", " [T.pack (show n) <> " " <> s | s <- nub statuses, let n = length (filter (== s) statuses)]

-- sync -------------------------------------------------------------------------

-- | How one module ended in @lask sync@.
data ModuleRow = ModuleRow
  { mrPath :: Text,
    mrSource :: Text,
    mrRequested :: Text,
    mrRev :: Maybe Text,
    mrHash :: Maybe Text,
    mrStatus :: Text,
    mrTone :: Tone,
    mrSeconds :: Maybe Double
  }

-- | @lask sync@ (spec 11.7): fetch and verify every declared dependency
-- (including transitive ones) into the cache, then materialize every
-- image the program requires, and record both in the lock, reporting
-- each step as it goes and listing every module and image at the end.
-- The only subcommand allowed to access the network or to start a
-- build. With @--prune@, a dependency no module of the project
-- imports is removed first. With a function, only the images it
-- reaches are materialized, and the lock keeps what it holds of the
-- others.
cmdSync :: CommonOpts -> Bool -> Bool -> [Text] -> IO ()
cmdSync opts frozen prune function = do
  began <- getCurrentTime
  paths <- projectPaths opts
  mDf <- loadDepsOrExit opts paths
  prior <- loadLockMaybe paths
  sites <- projectImports (pBase paths)
  let declared = maybe Map.empty depsEntries mDf
      imported = Set.fromList (map isDep sites)
      unused = [n | n <- Map.keys declared, not (n `Set.member` imported)]
      removing = if prune then unused else []
  -- Under --frozen nothing is written, so a dependency to prune makes
  -- the files out of date.
  when (frozen && not (null removing)) $ do
    TIO.hPutStrLn stderr $
      codeText EModuleLockStale <> ": unused dependencies would be removed: " <> T.intercalate ", " removing <> " (--frozen)"
    exitWith (ExitFailure 1)
  pcolor <- colorFor (optNoColor opts) stderr
  withProgress (optLogJson opts) pcolor $ \pg -> do
    -- Modules. A heading with nothing under it would only repeat the
    -- summary's.
    unless (Map.null declared) $ section pg "Modules"
    let kept = Map.filterWithKey (\k _ -> k `notElem` removing) declared
        df = maybe emptyDepsFile (\d -> d {depsEntries = kept}) mDf
        pruned =
          [ ModuleRow n (sourceText e) (requestedOf e) (lockedEntry prior n >>= lkRev) (lkHash <$> lockedEntry prior n) "pruned" ToneWarn Nothing
          | (n, e) <- Map.toList declared,
            n `elem` removing
          ]
    mapM_ (\r -> note pg ("  - " <> mrPath r <> "  pruned: no module imports it")) pruned
    timings <- newIORef Map.empty
    let around path entry act = do
          it <- start pg "deps" Nothing path ("resolving " <> sourceText entry <> "@" <> requestedOf entry)
          r <- act
          secs <- case r of
            Right p
              | pinFetched p -> finish it True ("fetched " <> shortRev (pinRev p))
              | otherwise -> finish it True "present"
            Left d -> finish it False ("failed: " <> codeText (diagCode d))
          modifyIORef' timings (Map.insert path secs)
          pure r
    results <-
      if Map.null kept
        then pure []
        else syncAll (pCache paths) (lockedEntry prior) around df
    secsBy <- readIORef timings
    let moduleRows =
          pruned
            <> [ case status of
                   Right p ->
                     ModuleRow path (sourceText e) (requestedOf e) (pinRev p <|> (lockedEntry prior path >>= lkRev)) (Just (pinHash p)) (if pinFetched p then "fetched" else "present") ToneOk (Map.lookup path secsBy)
                   Left d ->
                     ModuleRow path (sourceText e) (requestedOf e) Nothing Nothing ("failed: " <> codeText (diagCode d)) ToneBad (Map.lookup path secsBy)
               | (path, e, status) <- results
               ]
        modulesOk = all (isRight . third) results
        newModules = lockedModules results
        baseLock = LockFile newModules (maybe Map.empty lockImages prior)
        changedModules = Just newModules /= fmap lockModules prior
    unless modulesOk $ do
      summary opts began moduleRows [] "lask.lock.json unchanged"
      mapM_ (\(p, d) -> TIO.hPutStrLn stderr (p <> ": " <> renderDiagsLines (optLogJson opts) [d])) [(p, d) | (p, _, Left d) <- results]
      exitWith (ExitFailure 3)
    when (frozen && changedModules) $ do
      summary opts began moduleRows [] "lask.lock.json unchanged"
      TIO.hPutStrLn stderr (codeText EModuleLockStale <> ": the lock file is out of date (--frozen)")
      exitWith (ExitFailure 1)
    -- The modules are written before the images are resolved: reading
    -- the program needs them locked.
    unless frozen $ do
      when (prune && not (null removing)) $
        BL.writeFile (pDeps paths) (renderDepsFile df)
      BL.writeFile (pLock paths) (renderLockFile baseLock)
    -- Images.
    compiledE <- compileFile (optModule opts)
    compiled <- case compiledE of
      Right c -> pure c
      Left ds -> do
        -- A program that does not compile keeps its modules synced; its
        -- images cannot be enumerated.
        summary opts began moduleRows [] "lask.lock.json updated (modules only)"
        TIO.hPutStrLn stderr (renderDiagsLines (optLogJson opts) ds)
        exitWith (ExitFailure 1)
    let core = compiledCore compiled
    scope <- case function of
      [] -> pure Nothing
      ws -> Just . fst <$> cliFunctionNamed opts compiled ws
    -- The images a function does not reach are left alone, but that the
    -- lock is behind the program on them can still be told.
    behind <- maybe (pure []) (\key -> outdatedElsewhere core key (lockImages baseLock)) scope
    let behindText = "the lock file is out of date on images '" <> T.unwords function <> "' does not use: " <> T.intercalate ", " (map (T.drop 1) behind)
    when (frozen && not (null behind)) $ do
      summary opts began moduleRows [] "lask.lock.json unchanged"
      TIO.hPutStrLn stderr (codeText EModuleLockStale <> ": " <> behindText <> " (--frozen); run 'lask sync'")
      exitWith (ExitFailure 1)
    backend <- resolveBackend
    (materialized, mats) <- materialize backend pg core scope (lockImages baseLock)
    (images, probes) <- probeCommands backend core mats (lockImages baseLock) materialized
    let updated = baseLock {lockImages = images}
        commandFailures =
          concat
            [ case p of
                Probed key rs -> [codeText EIoCommandMissing <> ": '" <> w <> "' is declared on " <> T.drop 1 key <> ", which does not provide it" | (w, False) <- rs]
                NoShell key ws why -> [codeText EIoCommandMissing <> ": " <> T.drop 1 key <> " cannot start /bin/sh (" <> why <> "), so it provides none of " <> T.intercalate ", " ["'" <> w <> "'" | w <- ws]]
                ProbeFailed key why -> [codeText EIoEnvResolve <> ": the commands of " <> T.drop 1 key <> " could not be probed: " <> why]
            | p <- probes
            ]
    when (frozen && updated /= baseLock) $ do
      imageSummary <- imageSummaryRows paths (Just updated) mats
      summary opts began moduleRows imageSummary "lask.lock.json unchanged"
      TIO.hPutStrLn stderr (codeText EModuleLockStale <> ": the images in the lock file are out of date (--frozen)")
      exitWith (ExitFailure 1)
    let failures = [(irHead (matRow m), e) | m <- mats, Failed e <- [matOutcome m]]
        -- An image that failed has no pin to record, and the pins it
        -- would replace are still the last ones that worked: a failed
        -- materialization leaves the images in the lock as they were,
        -- as a failed module leaves the whole lock (11.7).
        recorded = if null failures then updated else baseLock
        changed = Just recorded /= prior
    unless frozen $ when (recorded /= baseLock) $ BL.writeFile (pLock paths) (renderLockFile recorded)
    -- The cache entries of the modules pruned, and of those under them.
    when (prune && pOwnCache paths && not frozen) $
      cleanCache paths (Set.fromList (map lkHash (Map.elems (lockModules recorded)))) (map lkHash (Map.elems (maybe Map.empty lockModules prior)))
    imageSummary <- imageSummaryRows paths (Just recorded) mats
    let written
          | frozen = "lask.lock.json unchanged"
          | prune && not (null removing) = "lask.json and lask.lock.json updated"
          | changed && not (null failures) = "lask.lock.json updated (modules only)"
          | changed = "lask.lock.json updated"
          | otherwise = "lask.lock.json unchanged"
    summary opts began moduleRows imageSummary written
    let dropped = Map.keys (maybe Map.empty lockImages prior) `minus` Map.keys (lockImages recorded)
    unless (null dropped) $
      note pg ("images no longer required (kept on " <> cbDaemon backend <> "): " <> T.intercalate ", " (map (T.drop 1) dropped))
    unless (null behind) $
      note pg ("warning: " <> behindText <> " (lask sync updates it)")
    unless prune $
      mapM_
        (\n -> note pg ("warning: '" <> n <> "' is declared in lask.json but no module imports it (lask sync --prune removes it)"))
        unused
    mapM_ (\(h, e) -> TIO.hPutStrLn stderr (shortPath h <> ": " <> e)) failures
    mapM_ (TIO.hPutStrLn stderr) commandFailures
    if null failures && null commandFailures then exitSuccess else exitWith (ExitFailure 3)
  where
    third (_, _, c) = c
    minus a b = [x | x <- a, x `notElem` b]

-- | One image of the summary: its row, as the table shows it.
data ImageLine = ImageLine
  { ilEnvironment :: Text,
    ilKind :: Text,
    ilPinned :: Maybe Text,
    ilRequiredBy :: [Text],
    ilStatus :: Text,
    ilTone :: Tone,
    ilSeconds :: Maybe Double
  }

imageSummaryRows :: Paths -> Maybe LockFile -> [Materialized] -> IO [ImageLine]
imageSummaryRows paths lock mats =
  pure
    [ ImageLine
        (environmentLabel (matRow m))
        (irKind (matRow m))
        (matPinned m)
        (map (requirerLabel paths lock) (irRequiredBy (matRow m)))
        status
        tone
        (Just (matSeconds m))
    | m <- mats,
      let (status, tone) = case matOutcome m of
            Pulled -> ("pulled", ToneOk)
            AlreadyPresent -> ("present", ToneOk)
            Built -> ("built", ToneOk)
            Failed e -> ("failed: " <> T.takeWhile (/= ':') e, ToneBad)
    ]

-- | The tables @lask sync@ ends with, and the line under them.
summary :: CommonOpts -> UTCTime -> [ModuleRow] -> [ImageLine] -> Text -> IO ()
summary opts began modules images written = do
  now <- getCurrentTime
  let total = realToFrac (diffUTCTime now began) :: Double
  if outputJson opts
    then
      printJson opts $
        A.object
          [ ("modules", A.toJSON (map moduleJson modules)),
            ("images", A.toJSON (map imageJson images)),
            ("lock", A.String written),
            ("seconds", A.toJSON total)
          ]
    else do
      TIO.putStrLn "Modules"
      if null modules
        then TIO.putStrLn "  (no dependencies declared)"
        else
          printTable
            opts
            ["NAME", "SOURCE", "REQUESTED", "REV", "HASH", "STATUS", "TIME"]
            [ [plain (mrPath r), plain (mrSource r), plain (mrRequested r), plain (shortRev (mrRev r)), plain (maybe "—" shortDigest (mrHash r)), toned (mrTone r) (mrStatus r), plain (maybe "" formatSeconds (mrSeconds r))]
            | r <- modules
            ]
      TIO.putStrLn ""
      TIO.putStrLn "Images"
      if null images
        then TIO.putStrLn "  (no images required)"
        else
          printTable
            opts
            ["ENVIRONMENT", "KIND", "PINNED", "REQUIRED BY", "STATUS", "TIME"]
            [ [plain (shortPath (ilEnvironment l)), plain (ilKind l), plain (maybe "—" shortDigest (ilPinned l)), plain (requiredCell (ilRequiredBy l)), toned (ilTone l) (ilStatus l), plain (maybe "" formatSeconds (ilSeconds l))]
            | l <- images
            ]
      TIO.putStrLn ""
      let mods = [mrStatus r | r <- modules]
          imgs = [T.takeWhile (/= ':') (ilStatus l) | l <- images]
      TIO.putStrLn $
        plural (length modules) "module"
          <> (if null mods then "" else " (" <> tally (map (T.takeWhile (/= ':')) mods) <> ")")
          <> ", "
          <> plural (length images) "image"
          <> (if null imgs then "" else " (" <> tally imgs <> ")")
          <> " in "
          <> formatSeconds total
          <> " — "
          <> written
  where
    moduleJson r =
      A.object
        [ ("name", A.String (mrPath r)),
          ("source", A.String (mrSource r)),
          ("requested", A.String (mrRequested r)),
          ("rev", maybe A.Null A.String (mrRev r)),
          ("hash", maybe A.Null A.String (mrHash r)),
          ("status", A.String (mrStatus r)),
          ("seconds", maybe A.Null A.toJSON (mrSeconds r))
        ]
    imageJson l =
      A.object
        [ ("environment", A.String (ilEnvironment l)),
          ("kind", A.String (ilKind l)),
          ("pinned", maybe A.Null A.String (ilPinned l)),
          ("required_by", A.toJSON (ilRequiredBy l)),
          ("status", A.String (ilStatus l)),
          ("seconds", maybe A.Null A.toJSON (ilSeconds l))
        ]

-- | Remove cache entries no remaining module uses. Only hashes of
-- modules just removed are considered, so a cache entry the lock never
-- named is left alone.
cleanCache :: Paths -> Set.Set Text -> [Text] -> IO ()
cleanCache paths keep hashes =
  mapM_
    ( \h -> unless (h `Set.member` keep) $ do
        let dir = cachePathFor (pCache paths) h False
            file = cachePathFor (pCache paths) h True
        isDir <- doesDirectoryExist dir
        isFileEntry <- doesFileExist file
        _ <- try (when isDir (removeDirectoryRecursive dir)) :: IO (Either IOException ())
        _ <- try (when isFileEntry (removeFile file)) :: IO (Either IOException ())
        pure ()
    )
    hashes

-- deps add ---------------------------------------------------------------------

-- | @lask deps add@: declare the entry, then resolve the whole project
-- file the way @sync@ does. The new entry is pinned on first use:
-- its content hash and, for git, the commit it came from. Every other
-- entry is verified against what the lock already pins, and the lock's
-- images are kept. Nothing is written unless every entry resolves.
cmdDepsAdd :: CommonOpts -> Text -> DepsAddSource -> IO ()
cmdDepsAdd opts name source = do
  unless (isLowerIdent name) $
    usageError opts ("dependency name must be a lower-case identifier: '" <> name <> "'")
  paths <- projectPaths opts
  entry <- case source of
    AddGit url (Just rev) -> pure (DepGit url rev)
    AddGit url Nothing -> do
      -- The URL is checked before git sees it; the tag found is
      -- checked with the entry below.
      either (\d -> diagExit opts d 1) pure (validateSource name (DepGit url "latest"))
      found <- latestGitTag url
      case found of
        Left e -> diagExit opts (mkDiagnostic EIoEnvResolve StageIo NoSpan e) 3
        Right tag -> do
          unless (optLogJson opts) $
            TIO.hPutStrLn stderr (name <> ": resolved the latest release tag " <> tag)
          pure (DepGit url tag)
    AddUrl url -> pure (DepUrl url)
  -- The entry reaches git and curl without passing through the project
  -- file's parser, so it is checked the same way here.
  either (\d -> diagExit opts d 1) pure (validateSource name entry)
  existing <- fromMaybe emptyDepsFile <$> loadDepsOrExit opts paths
  prior <- loadLockMaybe paths
  let updated = existing {depsEntries = Map.insert name entry (depsEntries existing)}
      -- The entry being added, and whatever it pulled in before, is
      -- resolved afresh; the rest keeps its pins.
      locked path = if underPath name path then Nothing else lockedEntry prior path
  results <- syncAll (pCache paths) locked (\_ _ act -> act) updated
  let failures = [(p, d) | (p, _, Left d) <- results]
  unless (null failures) $ do
    mapM_ (\(p, d) -> TIO.hPutStrLn stderr (p <> ": " <> renderDiagsLines (optLogJson opts) [d])) failures
    exitWith (ExitFailure 3)
  BL.writeFile (pDeps paths) (renderDepsFile updated)
  BL.writeFile (pLock paths) . renderLockFile $
    LockFile (lockedModules results) (maybe Map.empty lockImages prior)
  case [pinHash p | (path, _, Right p) <- results, path == name] of
    hash : _ -> TIO.putStrLn (name <> " " <> hash)
    [] -> pure ()
  exitSuccess
  where
    isLowerIdent t = case T.uncons t of
      Just (c, rest) -> (c >= 'a' && c <= 'z' || c == '_') && T.all identChar rest
      Nothing -> False
    identChar c = c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c >= '0' && c <= '9' || c == '_'

-- deps list --------------------------------------------------------------------

-- | One dependency as @lask deps list@ shows it.
data DepRow = DepRow
  { drPath :: Text,
    drSource :: Text,
    drRequested :: Maybe Text,
    drLocked :: Maybe LockEntry,
    drStatus :: Text,
    drTone :: Tone
  }

-- | @lask deps list@ (spec 11.5): every dependency, direct and
-- transitive, with what @lask.json@ requests, what the lock pins, and
-- whether the two agree, the cache holds it, and a module imports it.
-- Reads the project file, the lock and the cache; no network.
cmdDepsList :: CommonOpts -> IO ()
cmdDepsList opts = do
  paths <- projectPaths opts
  mDf <- loadDepsOrExit opts paths
  lockE <- loadLockFile (pLock paths)
  lock <- case lockE of
    Left d -> diagExit opts d 1
    Right l -> pure l
  sites <- projectImports (pBase paths)
  let declared = maybe Map.empty depsEntries mDf
      locked = maybe Map.empty lockModules lock
      imported = Set.fromList (map isDep sites)
      allPaths = Set.toList (Set.fromList (Map.keys declared <> Map.keys locked))
  rows <- forM allPaths $ \path -> do
    let l = Map.lookup path locked
        (parent, name) = case T.breakOnEnd ">" path of
          ("", n) -> (Nothing, n)
          (p, n) -> (Just (T.dropEnd 1 p), n)
    -- What declares it: lask.json for a direct dependency, the
    -- project file of its parent's fetched tree for a transitive one.
    declaredBy <- case parent of
      Nothing -> pure (Right (Map.lookup name declared))
      Just p -> case Map.lookup p locked of
        Nothing -> pure (Left ())
        Just pl -> do
          let root = cachePathFor (pCache paths) (lkHash pl) False
          present <- doesDirectoryExist root
          if not present
            then pure (Left ())
            else do
              sub <- loadDepsFile (root </> defaultDepsFileName)
              pure $ case sub of
                Right m -> Right (m >>= Map.lookup name . depsEntries)
                Left _ -> Left ()
    cached <- case l of
      Just e -> holdsPinned (cachePathFor (pCache paths) (lkHash e) (isSingleFile e)) (lkHash e) (isSingleFile e)
      Nothing -> pure False
    let entry = either (const Nothing) id declaredBy
        (status, tone) = case (declaredBy, l) of
          (Right (Just _), Nothing) -> ("not locked (lask sync)", ToneWarn)
          (Right Nothing, Just _)
            | isNothing parent -> ("not in lask.json (lask sync drops it)", ToneWarn)
            | otherwise -> ("not declared by its parent (lask sync drops it)", ToneWarn)
          (Left (), Just _) -> ("unknown: its parent is not cached (lask sync)", ToneWarn)
          (_, Just e)
            | Just d <- entry, Just why <- lockDisagreement d e -> ("stale: " <> why <> " (lask sync)", ToneWarn)
            | isNothing parent, not (name `Set.member` imported) -> ("unused (lask sync --prune)", ToneWarn)
            | not cached -> ("not cached (lask sync)", ToneWarn)
            | otherwise -> ("ok", ToneOk)
          _ -> ("unknown", ToneWarn)
        source = maybe (maybe "—" lockSourceText l) sourceText entry
    pure (DepRow path source (requestedOf <$> entry) l status tone)
  if outputJson opts
    then
      printJson opts . A.toJSON $
        [ A.object
            [ ("name", A.String (drPath r)),
              ("source", A.String (drSource r)),
              ("requested", maybe A.Null A.String (drRequested r)),
              ("locked", maybe A.Null A.String (drLocked r >>= lkRequested)),
              ("rev", maybe A.Null A.String (drLocked r >>= lkRev)),
              ("hash", maybe A.Null (A.String . lkHash) (drLocked r)),
              ("status", A.String (drStatus r))
            ]
        | r <- rows
        ]
    else
      if null rows
        then TIO.putStrLn "no dependencies declared"
        else do
          printTable
            opts
            ["NAME", "SOURCE", "REQUESTED", "LOCKED", "REV", "HASH", "STATUS"]
            [ [ plain (drPath r),
                plain (drSource r),
                plain (dash (drRequested r)),
                plain (dash (drLocked r >>= lkRequested)),
                plain (shortRev (drLocked r >>= lkRev)),
                plain (maybe "—" (shortDigest . lkHash) (drLocked r)),
                toned (drTone r) (drStatus r)
              ]
            | r <- rows
            ]
          let direct = length [() | r <- rows, not (">" `T.isInfixOf` drPath r)]
          TIO.putStrLn ""
          TIO.putStrLn $
            T.pack (show (length rows))
              <> (if length rows == 1 then " dependency" else " dependencies")
              <> " ("
              <> T.pack (show direct)
              <> " direct, "
              <> T.pack (show (length rows - direct))
              <> " transitive): "
              <> tally [T.strip (T.takeWhile (\c -> c /= ':' && c /= '(') (drStatus r)) | r <- rows]
  exitSuccess
  where
    isSingleFile e = maybe False (".lask" `T.isSuffixOf`) (lkUrl e)

-- deps graph -------------------------------------------------------------------

-- | @lask deps graph@ (spec 11.5): the dependency graph the lock
-- records, from the entry module down. With a name, only the paths
-- that reach it; with @--depth@, only that many levels.
cmdDepsGraph :: CommonOpts -> Maybe Text -> Maybe Int -> IO ()
cmdDepsGraph opts target depth = do
  paths <- projectPaths opts
  lock <- loadLockOrExit opts
  let locked = lockModules lock
      allPaths = Map.keys locked
      lastName p = last (T.splitOn ">" p)
      childrenOf parent =
        sort
          [ p
          | p <- allPaths,
            case parent of
              Nothing -> not (">" `T.isInfixOf` p)
              Just q -> (q <> ">") `T.isPrefixOf` p && not (">" `T.isInfixOf` T.drop (T.length q + 1) p)
          ]
      reaches p = maybe True (\n -> any (\q -> underPath p q && lastName q == n) allPaths) target
      label p = case Map.lookup p locked of
        Just e ->
          lastName p
            <> "  "
            <> lockSourceText e
            <> maybe "" ("@" <>) (lkRequested e)
            <> maybe "" (\r -> " (" <> T.take 7 r <> ")") (lkRev e)
            <> (if Just (lastName p) == target then "  ◀" else "")
        Nothing -> lastName p
  case target of
    Just n | n `notElem` map lastName allPaths -> usageError opts ("no such dependency in the lock file: '" <> n <> "'")
    _ -> pure ()
  let tree level parent =
        [ Node p (tree (level + 1) (Just p))
        | maybe True (level <) depth,
          p <- childrenOf parent,
          reaches p
        ]
      roots = tree 0 Nothing
      root = T.pack (takeFileName (optModule opts))
  _ <- pure paths
  if outputJson opts
    then
      let node (Node p kids) =
            A.object
              [ ("name", A.String (lastName p)),
                ("path", A.String p),
                ("source", maybe A.Null (A.String . lockSourceText) (Map.lookup p locked)),
                ("requested", maybe A.Null A.String (Map.lookup p locked >>= lkRequested)),
                ("rev", maybe A.Null A.String (Map.lookup p locked >>= lkRev)),
                ("dependencies", A.toJSON (map node kids))
              ]
       in printJson opts (A.object [("module", A.String root), ("dependencies", A.toJSON (map node roots))])
    else do
      TIO.putStrLn root
      let render prefix nodes =
            concat
              [ (prefix <> (if lastOne then "└── " else "├── ") <> label p)
                  : render (prefix <> (if lastOne then "    " else "│   ")) kids
              | (i, Node p kids) <- zip [1 :: Int ..] nodes,
                let lastOne = i == length nodes
              ]
      mapM_ TIO.putStrLn (render "" roots)
  exitSuccess

-- | A dependency in the graph, by its lock path, and what it depends on.
data Node = Node Text [Node]

-- deps rm ----------------------------------------------------------------------

-- | @lask deps rm@ (spec 11.5): remove a direct dependency from
-- @lask.json@ and the lock, with the dependencies under it, the cache
-- entries nothing else uses, and the images no module requires any
-- more. Refused while a module of the project still imports it. No
-- network.
cmdDepsRm :: CommonOpts -> Text -> IO ()
cmdDepsRm opts name = do
  paths <- projectPaths opts
  df <- fromMaybe emptyDepsFile <$> loadDepsOrExit opts paths
  prior <- loadLockMaybe paths
  unless (name `Map.member` depsEntries df) $ do
    let owners = [T.intercalate ">" (init segs) | p <- maybe [] (Map.keys . lockModules) prior, let segs = T.splitOn ">" p, length segs > 1, last segs == name]
    usageError opts $ case owners of
      o : _ -> "'" <> name <> "' is a dependency of '" <> o <> "', not of this project; remove '" <> T.takeWhile (/= '>') o <> "' instead"
      [] -> "no such dependency in lask.json: '" <> name <> "'"
  sites <- filter ((== name) . isDep) <$> projectImports (pBase paths)
  unless (null sites) $
    usageError opts $
      "'" <> name <> "' is still imported; remove the imports first:\n"
        <> T.intercalate "\n" ["  " <> T.pack (isFile s) <> ":" <> T.pack (show (isLine s)) | s <- sites]
  let df' = df {depsEntries = Map.delete name (depsEntries df)}
      priorModules = maybe Map.empty lockModules prior
      (gone, keptModules) = Map.partitionWithKey (\p _ -> underPath name p) priorModules
  BL.writeFile (pDeps paths) (renderDepsFile df')
  -- The images the program still requires: read the program again,
  -- without the dependency. One that does not compile keeps them all.
  compiledE <- compileFile (optModule opts)
  let priorImages = maybe Map.empty lockImages prior
  keptImages <- case compiledE of
    Right c -> do
      let keys = Set.fromList (map irKey (imageRows (compiledCore c) Nothing))
      pure (Map.filterWithKey (\k _ -> k `Set.member` keys) priorImages)
    Left _ -> pure priorImages
  when (isJust prior) $
    BL.writeFile (pLock paths) (renderLockFile (LockFile keptModules keptImages))
  when (pOwnCache paths) $
    cleanCache paths (Set.fromList (map lkHash (Map.elems keptModules))) (map lkHash (Map.elems gone))
  TIO.putStrLn ("removed " <> name <> " from lask.json")
  unless (Map.null gone) $
    TIO.putStrLn ("removed from lask.lock.json: " <> T.intercalate ", " (Map.keys gone))
  let dropped = Map.keys priorImages `minus` Map.keys keptImages
  unless (null dropped) $ do
    backend <- resolveBackend
    TIO.putStrLn ("images no longer required (kept on " <> cbDaemon backend <> "): " <> T.intercalate ", " (map (T.drop 1) dropped))
  exitSuccess
  where
    minus a b = [x | x <- a, x `notElem` b]

-- envs list --------------------------------------------------------------------

-- | @lask envs list@ (spec 11.4): every environment the program can
-- run in, what the lock resolves it to, what requires it, and whether
-- its image is on the container engine (10.10). The engine is asked
-- once, read only; when it cannot be reached a warning says so and the status is
-- @?@. No network, no pull, no build.
cmdEnvsList :: CommonOpts -> [Text] -> IO ()
cmdEnvsList opts function = do
  compiledE <- compileFile (optModule opts)
  compiled <- case compiledE of
    Right c -> pure c
    Left _ -> compileOrExit opts
  paths <- projectPaths opts
  let core = compiledCore compiled
  scope <- case function of
    [] -> pure Nothing
    ws ->
      -- A public function of the entry module, as run takes it (spec 11.2).
      Just . fst <$> cliFunctionNamed opts compiled ws
  lock <- loadLockMaybe paths
  backend <- resolveBackend
  daemon <- daemonReachable backend
  case daemon of
    Left e -> TIO.hPutStrLn stderr ("warning: cannot reach " <> cbDaemon backend <> " (" <> e <> "); image status is not checked")
    Right () -> pure ()
  let uses = collectHeadUses core scope
      locals = sort (nub [huBy u | u@(HeadUse HeadLocal _) <- uses])
      images = maybe Map.empty lockImages lock
  imageLines <- forM (imageRows core scope) $ \row -> do
    pinned <- pinnedOf (pBase paths) images row
    (status, tone) <- case (pinned, daemon) of
      (Nothing, _)
        | irKind row == "registry" -> pure ("not pinned (lask sync)", ToneWarn)
        | otherwise -> pure ("not built (lask sync)", ToneWarn)
      (Just _, Left _) -> pure ("?", ToneWarn)
      (Just p, Right ()) -> do
        ok <- isPresent backend p
        pure (if ok then ("present", ToneOk) else ("missing (lask sync)", ToneBad))
    pure (ImageLine (environmentLabel row) (irKind row) pinned (map (requirerLabel paths lock) (irRequiredBy row)) status tone Nothing)
  let localLine = [ImageLine "#local" "local" Nothing (map (requirerLabel paths lock) locals) "ok" ToneOk Nothing | not (null locals)]
      lines' = localLine <> imageLines
  if outputJson opts
    then
      printJson opts . A.toJSON $
        [ A.object
            [ ("environment", A.String (ilEnvironment l)),
              ("kind", A.String (ilKind l)),
              ("pinned", maybe A.Null A.String (ilPinned l)),
              ("required_by", A.toJSON (ilRequiredBy l)),
              ("status", A.String (ilStatus l))
            ]
        | l <- lines'
        ]
    else
      if null lines'
        then TIO.putStrLn "no environments"
        else do
          printTable
            opts
            ["ENVIRONMENT", "KIND", "PINNED", "REQUIRED BY", "STATUS"]
            [ [plain (shortPath (ilEnvironment l)), plain (ilKind l), plain (maybe "—" shortDigest (ilPinned l)), plain (requiredCell (ilRequiredBy l)), toned (ilTone l) (ilStatus l)]
            | l <- lines'
            ]
          let kinds = [ilKind l | l <- lines']
              pinnedCount = length [() | l <- imageLines, isJust (ilPinned l)]
          TIO.putStrLn ""
          TIO.putStrLn $
            plural (length lines') "environment"
              <> " ("
              <> tally kinds
              <> "): "
              <> tally [if ilStatus l == "?" then "unknown" else T.strip (T.takeWhile (/= '(') (ilStatus l)) | l <- lines']
              <> "; "
              <> T.pack (show pinnedCount)
              <> " pinned in lask.lock.json"
  exitSuccess

-- envs commands ------------------------------------------------------------------

-- | One command as @lask envs commands@ lists it (spec 11.4).
data CommandLine = CommandLine
  { clModule :: Text,
    clLine :: Int,
    clDecl :: Text,
    clCommand :: Text,
    clPrograms :: [Text],
    -- | The environment expression as written, or @command "<word>"@
    -- for one dispatch selected.
    clVia :: Text,
    -- | Where it may run: each environment's label and kind.
    clEnvs :: [(Text, Text)]
  }

cmdEnvsCommands :: CommonOpts -> [Text] -> Bool -> IO ()
cmdEnvsCommands opts function verbose = do
  compiledE <- compileFile (optModule opts)
  compiled <- case compiledE of
    Right c -> pure c
    Left _ -> compileOrExit opts
  paths <- projectPaths opts
  let core = compiledCore compiled
  scope <- case function of
    [] -> pure Nothing
    ws ->
      -- A public function of the entry module, as run takes it (spec 11.2).
      Just . fst <$> cliFunctionNamed opts compiled ws
  lock <- loadLockMaybe paths
  let sites = Map.elems (Map.fromList [(csSpan c, c) | c <- collectCommandSites core scope])
      uses = Map.fromList [(cuSpan u, u) | u <- cpCommandUses core]
  sources <- fmap Map.fromList . forM (nub [f | CommandSite {csSpan = Span (Position f _ _) _} <- sites]) $ \f -> do
    r <- try (TIO.readFile f) :: IO (Either IOException Text)
    pure (f, either (const T.empty) id r)
  let slice sp = case sp of
        Span (Position f l1 c1) (Position _ l2 c2)
          | Just src <- Map.lookup f sources ->
              let ls = drop (l1 - 1) (take l2 (T.lines src))
               in case ls of
                    [] -> "?"
                    [one] -> T.take (c2 - c1) (T.drop (c1 - 1) one)
                    (first : more) -> T.intercalate "\n" (T.drop (c1 - 1) first : init more <> [T.take (c2 - 1) (last more)])
        _ -> "?"
      hole raw e = (if raw then "#!{" else "#{") <> slice (exprSpan e) <> "}"
      line' sp = case sp of
        Span (Position _ l _) _ -> l
        NoSpan -> 0
      toLine site =
        let use = Map.lookup (csSpan site) uses
            (command, programs) = case use of
              Just u ->
                ( joinLines (T.concat [piece p | p <- cuParts u]),
                  case programWords hole (cuParts u) of
                    Analysed ws -> map cwText ws
                    NotAnalysable _ _ -> ["(unanalysable)"]
                )
              Nothing -> (joinLines (slice (csSpan site)), ["(computed)"])
            -- A chunk is taken from the source, where a continuation
            -- line is still marked, to be joined with a single space.
            piece p = case p of
              TPChunk NoSpan t -> t
              TPChunk sp _ -> slice sp
              TPInterp e -> hole False e
              TPRaw e -> hole True e
            via = case use of
              Just CommandUse {cuEnv = Just _, cuWords = Spanned _ w : _} -> "command \"" <> w <> "\""
              _ -> joinLines (slice (coreSpan (csEnv site)))
         in CommandLine
              (moduleLabel paths lock (csModule site))
              (line' (csSpan site))
              (csDecl site)
              command
              programs
              via
              ([headLabel h | h <- Set.toList (csHeads site)] <> [("(dynamic)", "dynamic") | csDynamic site])
      cls = sortOn (\c -> (clModule c, clLine c)) (map toLine sites)
      envs = sortOn envOrder (nub (sort (concatMap clEnvs cls)))
      envOrder (label, kind) = (case kind of "local" -> 0 :: Int; "dynamic" -> 2; _ -> 1, label)
      inEnv e = [c | c <- cls, e `elem` clEnvs c]
      usedBy c
        | length (clEnvs c) > 1 = clModule c <> ": " <> clDecl c <> " (" <> clVia c <> ")"
        | otherwise = clModule c <> ": " <> clDecl c
      programRows e = Map.toList (Map.fromListWith (flip (<>)) [(p, [usedBy c]) | c <- inEnv e, p <- clPrograms c])
      shownVia (label, _) c = if clVia c == label then Nothing else Just (clVia c)
  if outputJson opts
    then
      printJson opts . A.toJSON $
        [ A.object
            [ ("environment", A.String label),
              ("kind", A.String kind),
              ( "programs",
                A.toJSON
                  [A.object [("program", A.String p), ("used_by", A.toJSON (nub (sort by)))] | (p, by) <- programRows e]
              ),
              ( "commands",
                A.toJSON
                  [ A.object
                      [ ("command", A.String (clCommand c)),
                        ("programs", A.toJSON (clPrograms c)),
                        ("module", A.String (clModule c)),
                        ("line", A.toJSON (clLine c)),
                        ("declaration", A.String (clDecl c)),
                        ("via", maybe A.Null A.String (shownVia e c))
                      ]
                  | c <- inEnv e
                  ]
              )
            ]
        | e@(label, kind) <- envs
        ]
    else
      if null cls
        then TIO.putStrLn "no commands"
        else do
          if verbose
            then do
              color <- colorFor (optNoColor opts) stdout
              forM_ envs $ \e@(label, _) -> do
                TIO.putStrLn (shortPath label)
                -- The table is aligned under a header of no text,
                -- which is left out.
                mapM_ (TIO.putStrLn . ("  " <>)) . drop 1 . renderTable color ["", "", ""] $
                  [ [plain (clModule c <> ":" <> T.pack (show (clLine c))), plain (clDecl c), plain (clCommand c <> maybe "" ("  ← " <>) (shownVia e c))]
                  | c <- inEnv e
                  ]
            else
              printTable
                opts
                ["ENVIRONMENT", "PROGRAM", "USED BY"]
                [ [plain (shortPath label), plain p, plain (requiredCell by)]
                | e@(label, _) <- envs,
                  (p, by) <- programRows e
                ]
          let images = length [() | (_, kind) <- envs, kind /= "dynamic"]
              dynamic = any ((== "dynamic") . snd) envs
          TIO.putStrLn ""
          TIO.putStrLn $
            plural images "environment"
              <> (if dynamic then " and (dynamic)" else "")
              <> ": "
              <> plural (length (nub (sort (concatMap clPrograms cls)))) "program"
              <> " in "
              <> plural (length cls) "command"
  exitSuccess
  where
    -- A continuation line is joined to the one before it (6.6).
    joinLines t = case T.lines t of
      [] -> t
      ls -> foldl1 joinTwo ls
    joinTwo a b = case T.stripSuffix "\\" (T.stripEnd a) of
      Just a' -> T.stripEnd a' <> " " <> T.stripStart b
      Nothing -> a <> "; " <> T.stripStart b

-- | An environment as @lask envs commands@ heads it, and its kind.
headLabel :: HeadImage -> (Text, Text)
headLabel h = case h of
  HeadLocal -> ("#local", "local")
  HeadRegistry ref Nothing -> ("#" <> ref, "registry")
  HeadRegistry ref (Just p) -> ("#" <> ref <> " (" <> p <> ")", "registry")
  HeadRecipe r -> ("#" <> recipeSource (rcDockerfile r), "recipe")

-- envs files | network | access --------------------------------------------------

-- | Which of @envs files@, @envs network@ and @envs access@ is listing.
data AccessListing = ListFiles | ListNetwork | ListAccess
  deriving (Eq)

-- | The run options a listing shows, which are also what tells its
-- rows apart (spec 11.4).
listingOptions :: AccessListing -> [Text]
listingOptions l = case l of
  ListFiles -> ["base_mount", "base_access", "volumes", "read_only", "tmpfs"]
  ListNetwork -> ["network", "egress", "publish", "dns", "dns_search", "add_hosts"]
  ListAccess -> ["base_access", "volumes", "network", "egress", "publish"]

-- | One row: a head, or @(dynamic)@, with the options the listing
-- shows, and the uses in it.
data AccessRow = AccessRow
  { arHead :: Maybe HeadImage,
    arOpts :: Map.Map Text OptVal,
    arBy :: [Text],
    arSites :: [UseSite],
    -- | What the constraints covering its uses find (spec 10.11).
    arCheck :: Text
  }

cmdEnvsFiles :: CommonOpts -> [Text] -> Bool -> IO ()
cmdEnvsFiles opts function verbose = cmdEnvsAccessListing ListFiles opts function verbose

cmdEnvsNetwork :: CommonOpts -> [Text] -> IO ()
cmdEnvsNetwork opts function = cmdEnvsAccessListing ListNetwork opts function False

cmdEnvsAccess :: CommonOpts -> [Text] -> IO ()
cmdEnvsAccess opts function = cmdEnvsAccessListing ListAccess opts function False

-- | @lask envs files | network | access@ (spec 11.4): what the uses of
-- environments may reach past their containers, read statically, and
-- what the access constraints covering them find (spec 10.11).
cmdEnvsAccessListing :: AccessListing -> CommonOpts -> [Text] -> Bool -> IO ()
cmdEnvsAccessListing listing opts function verbose = do
  compiledE <- compileFileUnconstrained (optModule opts)
  compiled <- case compiledE of
    Right c -> pure c
    Left _ -> compileOrExit opts
  paths <- projectPaths opts
  let core = compiledCore compiled
  scope <- case function of
    [] -> pure Nothing
    ws ->
      -- A public function of the entry module, as run takes it (spec 11.2).
      Just . fst <$> cliFunctionNamed opts compiled ws
  lock <- loadLockMaybe paths
  let cons = snd (withinConstraints (compiledProgram compiled))
      sites = collectUseSites cons core scope
      shown = listingOptions listing
      -- A use a call resolved is shown under the declaration of the
      -- call, unless that is where the use is written.
      label site via = case via of
        Just (Via vm vd _)
          | (vm, vd) /= (usModule site, usDecl site) ->
              moduleLabel paths lock vm <> ": " <> vd <> " → " <> usDecl site
        _ -> moduleLabel paths lock (usModule site) <> ": " <> usDecl site
      entries =
        [ ((Just (tHead t), Map.filterWithKey (\k _ -> k `elem` shown) (tOpts t)), (label s (tVia t), s, targetCheck s t))
        | s <- sites,
          t <- Set.toList (usTargets s)
        ]
          <> [((Nothing, Map.empty), (label s Nothing, s, dynamicCheck s)) | s <- sites, usDynamic s || usParam s]
      grouped = Map.fromListWith (flip (<>)) [(k, [v]) | (k, v) <- entries]
      rows =
        sortOn rowOrder
          [ AccessRow h o (nub (sort [b | (b, _, _) <- vs])) [x | (_, x, _) <- vs] (worstCheck [c | (_, _, c) <- vs])
          | ((h, o), vs) <- Map.toList grouped
          ]
      rowOrder r = (kindOrder (rowKind r), rowLabel r)
      kindOrder k = case k of
        "local" -> 0 :: Int
        "dynamic" -> 2
        _ -> 1
  if outputJson opts
    then printJson opts (A.toJSON (map (rowJson listing verbose) rows))
    else
      if null rows
        then TIO.putStrLn "no environments"
        else do
          color <- colorFor (optNoColor opts) stdout
          case (listing, scope) of
            (ListAccess, Just key) -> TIO.putStrLn (renderBound (coveringsOf cons key))
            _ -> pure ()
          let (header, cellsOf) = case listing of
                ListFiles ->
                  ( ["ENVIRONMENT", "TARGET", "SOURCE", "ACCESS", "CHECK", "REQUIRED BY"],
                    \r ->
                      [ (if i == 0 then [plain (rowLabel r)] else [plain ""])
                          <> [plain t, plain s, plain a]
                          <> (if i == 0 then [checkCell (arCheck r), plain (requiredCell (arBy r))] else [plain "", plain ""])
                      | (i, (t, s, a)) <- zip [0 :: Int ..] (fileLines r)
                      ]
                  )
                ListNetwork ->
                  ( ["ENVIRONMENT", "NETWORK", "EGRESS", "INBOUND", "NAME RESOLUTION", "CHECK", "REQUIRED BY"],
                    \r -> [[plain (rowLabel r), plain (networkCell r), plain (egressCell r), plain (inboundCell r), plain (nameResolutionCell r), checkCell (arCheck r), plain (requiredCell (arBy r))]]
                  )
                ListAccess ->
                  ( ["ENVIRONMENT", "FILES", "NETWORK", "CHECK", "REQUIRED BY"],
                    \r -> [[plain (rowLabel r), plain (filesSummary r), plain (accessNetworkCell r <> (if hasInbound r then " + inbound !" else "")), checkCell (arCheck r), plain (requiredCell (arBy r))]]
                  )
              groups = map cellsOf rows
              rendered = renderTable color header (concat groups)
              -- Each row is followed by its literal file reads with
              -- --verbose, after the lines the row takes in the table.
              interleave ls [] = ls
              interleave ls ((r, g) : more) =
                let (mine, rest) = splitAt (length g) ls
                 in mine <> (if verbose then readLines r else []) <> interleave rest more
              readLines r =
                [ "  " <> moduleLabel paths lock (usModule s) <> ":" <> T.pack (show (spanLine (usSpan s))) <> "  " <> usDecl s <> "  " <> fn <> "  " <> p
                | s <- sortOn (\s -> (usModule s, spanLine (usSpan s))) (nubOn usSpan (arSites r)),
                  UseFile fn (Just p) <- [usKind s]
                ]
          mapM_ TIO.putStrLn (take 1 rendered <> interleave (drop 1 rendered) (zip rows groups))
          TIO.putStrLn ""
          TIO.putStrLn $
            plural (length rows) "row"
              <> " ("
              <> tally (map rowKind rows)
              <> "): "
              <> tally [if arCheck r == "—" then "unconstrained" else arCheck r | r <- rows]
  exitSuccess
  where
    spanLine sp = case sp of
      Span (Position _ l _) _ -> l
      NoSpan -> 0
    nubOn f = Map.elems . Map.fromList . map (\x -> (f x, x))

-- | What the constraints covering a use find for one environment it
-- may run in: @—@ when none covers it, or when what it reaches waits
-- on a parameter, which each call checks.
targetCheck :: UseSite -> Target -> Text
targetCheck s t
  | null (usUnder s) || targetParametric t = "—"
  | otherwise = case concat [checkAccess (cvConstraint cv) (targetAccess t) | cv <- usUnder s] of
      fs
        | any isExceeds fs -> "exceeded"
        | not (null fs) -> "unproven"
        | otherwise -> "ok"
  where
    isExceeds f = case f of
      Exceeds _ _ -> True
      Unproven _ -> False

-- | The same for an environment the program does not show.
dynamicCheck :: UseSite -> Text
dynamicCheck s
  -- A constraint that admits no use is exceeded whatever the
  -- environment is (spec 10.11).
  | (usDynamic s || usParam s) && any (\cv -> conRuns (cvConstraint cv) == Just []) (usUnder s) = "exceeded"
  | null (usUnder s) || not (usDynamic s) = "—"
  | otherwise = "unproven"

-- | The worst of what the uses of a row find.
worstCheck :: [Text] -> Text
worstCheck cs = case [c | c <- ["exceeded", "unproven", "ok"], c `elem` cs] of
  c : _ -> c
  [] -> "—"

checkCell :: Text -> Cell
checkCell c = case c of
  "ok" -> toned ToneOk c
  "exceeded" -> toned ToneBad c
  "unproven" -> toned ToneWarn c
  _ -> plain c

-- | The kind of a row, as @envs list@ names kinds.
rowKind :: AccessRow -> Text
rowKind r = maybe "dynamic" (snd . headLabel) (arHead r)

-- | A row's ENVIRONMENT: the head, with the names of the options it
-- is given among those the listing shows.
rowLabel :: AccessRow -> Text
rowLabel r = case arHead r of
  Nothing -> "(dynamic)"
  Just h ->
    shortPath (fst (headLabel h))
      <> (if Map.null (arOpts r) then "" else "{" <> T.intercalate "," (Map.keys (arOpts r)) <> "}")

-- | An option of a row: 'Nothing' when it is not given, or given null.
rowOpt :: AccessRow -> Text -> Maybe OptVal
rowOpt r k = case Map.lookup k (arOpts r) of
  Just (Known SNull) -> Nothing
  other -> other

-- | The strings of a list option; 'Nothing' when it is computed.
rowStrings :: AccessRow -> Text -> Maybe [Text]
rowStrings r k = case rowOpt r k of
  Nothing -> Just []
  Just (Known (SArr xs)) -> Just [t | SStr t <- xs]
  Just (Known (SStr t)) -> Just [t]
  _ -> Nothing

isLocalRow :: AccessRow -> Bool
isLocalRow r = arHead r == Just HeadLocal

-- | The mount of the base directory: where, and each key with its
-- mode; 'Nothing' for the table when it is computed.
baseMountOf :: AccessRow -> (Text, Maybe AccessTable)
baseMountOf r = (target, table)
  where
    target = case rowOpt r "base_mount" of
      Nothing -> defaultBaseMount
      Just (Known (SStr t)) -> t
      _ -> "(computed)"
    table = case rowOpt r "base_access" of
      Nothing -> Just (accessScalar ModeRw)
      Just (Known (SStr m)) -> either (const Nothing) (Just . accessScalar) (parseMode m)
      Just (Known (SMap kvs)) -> either (const Nothing) Just (accessTable [(k, v) | (k, SStr v) <- kvs])
      _ -> Nothing

-- | The lines of a row in @envs files@: target, source and access.
fileLines :: AccessRow -> [(Text, Text, Text)]
fileLines r
  | isLocalRow r = [("/", "(host)", "rw !")]
  | Nothing <- arHead r = [("(unknown)", "—", "—")]
  | otherwise = base <> volumes <> rootfs <> tmpfs
  where
    (target, table) = baseMountOf r
    base = case table of
      Just t -> [(if k == "." then target else target <> "/" <> k, k, modeText m) | (k, m) <- t]
      Nothing -> [(target, ".", "(computed)")]
    volumes = case rowStrings r "volumes" of
      Just vs ->
        [ (volTarget v, source (volSource v), modeText (volMode v) <> (if hostEquivalent (volSource v) then " ! (host)" else " !"))
        | Just v <- map parseVolume vs
        ]
      Nothing -> [("(computed)", "(volumes)", "(computed) !")]
    source s = case s of
      VolumeNamed n -> "volume:" <> n
      _ -> volumeSourceText s
    rootfs = case rowOpt r "read_only" of
      Just (Known (SBool True)) -> [("/", "(image)", "ro")]
      Just (Known _) -> [("/", "(image)", "rw")]
      Nothing -> [("/", "(image)", "rw")]
      Just _ -> [("/", "(image)", "(computed)")]
    tmpfs = case rowStrings r "tmpfs" of
      Just ts -> [(T.takeWhile (/= ':') t, "(tmpfs)", "rw") | t <- ts]
      Nothing -> [("(computed)", "(tmpfs)", "rw")]

-- | The entries of a row's @egress@: 'Nothing' when it is not given,
-- and @Just Nothing@ when it is computed (spec 10.12).
rowEgress :: AccessRow -> Maybe (Maybe [Text])
rowEgress r = case rowOpt r "egress" of
  Nothing -> Nothing
  Just (Known (SArr xs)) -> Just (Just [t | SStr t <- xs])
  Just _ -> Just Nothing

-- | NETWORK in @envs access@ and @envs secrets@: an egress with what
-- it lists.
accessNetworkCell :: AccessRow -> Text
accessNetworkCell r = case networkCell r of
  "egress" -> "egress: " <> egressCell r
  c -> c

egressCell :: AccessRow -> Text
egressCell r
  | Nothing <- arHead r = "(unknown)"
  | otherwise = case rowEgress r of
      Nothing -> "—"
      Just (Just []) -> "(none)"
      Just (Just es) -> T.intercalate ", " es
      Just Nothing -> "(computed)"

-- | The class of a row's network, and how it is written.
networkCell :: AccessRow -> Text
networkCell r
  | isLocalRow r = "host (unbounded) !"
  | Nothing <- arHead r = "(unknown)"
  | Just _ <- rowEgress r = "egress"
  | otherwise = case rowOpt r "network" of
      Nothing -> "default !"
      Just (Known (SStr v)) -> case classifyNetwork (Just v) of
        NetNone -> "none"
        NetDefault
          | v `elem` ["bridge", "default"] -> "default !"
          | otherwise -> v <> " (default) !"
        NetHost
          | v == "host" -> "host !"
          | otherwise -> v <> " (host) !"
      _ -> "(computed)"

inboundCell :: AccessRow -> Text
inboundCell r
  | Nothing <- arHead r = "(unknown)"
  | otherwise = case rowStrings r "publish" of
      Just [] -> "—"
      Just ps -> T.intercalate ", " ps <> " !"
      Nothing -> "(computed) !"

hasInbound :: AccessRow -> Bool
hasInbound r = arHead r /= Nothing && rowStrings r "publish" /= Just []

nameResolutionCell :: AccessRow -> Text
nameResolutionCell r
  | Nothing <- arHead r = "(unknown)"
  | otherwise = case nameResolution r of
      Just [] -> "default"
      Just es -> T.intercalate ", " es
      Nothing -> "(computed)"

-- | The entries of @dns@, @dns_search@ and @add_hosts@; 'Nothing' when
-- one of them is computed.
nameResolution :: AccessRow -> Maybe [Text]
nameResolution r = do
  dns <- rowStrings r "dns"
  search <- rowStrings r "dns_search"
  hs <- hosts
  pure (map ("dns " <>) dns <> map ("search " <>) search <> hs)
  where
    hosts = case rowOpt r "add_hosts" of
      Nothing -> Just []
      Just (Known (SMap kvs)) -> Just [k <> "=" <> v | (k, SStr v) <- kvs]
      _ -> Nothing

-- | A row's FILES in @envs access@.
filesSummary :: AccessRow -> Text
filesSummary r
  | isLocalRow r = "host (unbounded) !"
  | Nothing <- arHead r = "(unknown)"
  | otherwise = base <> volumes
  where
    base = case snd (baseMountOf r) of
      Just t -> T.intercalate ", " [k <> " " <> modeText m | (k, m) <- t]
      Nothing -> "(computed)"
    volumes = case rowStrings r "volumes" of
      Just vs -> case length [() | Just _ <- map parseVolume vs] of
        0 -> ""
        n -> "; " <> plural n "volume" <> " !"
      Nothing -> "; volumes (computed) !"

rowJson :: AccessListing -> Bool -> AccessRow -> A.Value
rowJson listing verbose r =
  A.object $
    [ ("environment", A.String (rowLabel r)),
      ("kind", A.String (rowKind r)),
      ("check", if arCheck r == "—" then A.Null else A.String (arCheck r)),
      ("required_by", A.toJSON (arBy r))
    ]
      <> [("files", files) | listing /= ListNetwork]
      <> [("reads", fileReads) | verbose]
      <> [("network", network) | listing /= ListFiles]
  where
    cell t
      | t == "(computed)" || t == "(computed) !" = A.Null
      | otherwise = A.String (T.strip (fromMaybe t (T.stripSuffix " !" t)))
    files =
      A.toJSON
        [ A.object [("target", cell t), ("source", A.String s), ("access", cell a)]
        | (t, s, a) <- fileLines r
        ]
    fileReads =
      A.toJSON
        [ A.object [("function", A.String fn), ("path", A.String p), ("declaration", A.String (usDecl s))]
        | s <- arSites r,
          UseFile fn (Just p) <- [usKind s]
        ]
    network =
      A.object
        [ ("class", A.String (netClass r)),
          ("name", maybe A.Null A.String (netName r)),
          ("egress", maybe A.Null (maybe A.Null A.toJSON) (rowEgress r)),
          ("inbound", entries (rowStrings r "publish")),
          ("name_resolution", entries (nameResolution r))
        ]
    -- What the row gives, as written; null when it is computed or the
    -- environment is not known.
    entries es
      | Nothing <- arHead r = A.Null
      | isLocalRow r = A.toJSON ([] :: [Text])
      | otherwise = maybe A.Null A.toJSON es
    netClass row
      | isLocalRow row = "host"
      | Nothing <- arHead row = "dynamic"
      | Just (Just _) <- rowEgress row = "egress"
      | Just Nothing <- rowEgress row = "computed"
      | otherwise = case rowOpt row "network" of
          Nothing -> "default"
          Just (Known (SStr v)) -> netClassText (classifyNetwork (Just v))
          _ -> "computed"
    netName row = case rowOpt row "network" of
      Just (Known (SStr v)) -> Just v
      _ -> Nothing

-- envs secrets --------------------------------------------------------------

-- | One row of @envs secrets@: a secret, or @(unknown)@, the channel it
-- is given by, and the environment, with the network options its
-- NETWORK column reads.
data SecretRow = SecretRow
  { srSecret :: Maybe Secret,
    srChannel :: Maybe Channel,
    srEnv :: AccessRow
  }

-- | @lask envs secrets@ (spec 11.4): which secret reaches which
-- environment, by which channel, read statically (spec 10.11), and
-- what the constraints covering the uses find of it.
cmdEnvsSecrets :: CommonOpts -> [Text] -> IO ()
cmdEnvsSecrets opts function = do
  compiledE <- compileFileUnconstrained (optModule opts)
  compiled <- case compiledE of
    Right c -> pure c
    Left _ -> compileOrExit opts
  paths <- projectPaths opts
  let core = compiledCore compiled
  scope <- case function of
    [] -> pure Nothing
    ws ->
      -- A public function of the entry module, as run takes it (spec 11.2).
      Just . fst <$> cliFunctionNamed opts compiled ws
  lock <- loadLockMaybe paths
  let cons = snd (withinConstraints (compiledProgram compiled))
      sites = collectUseSites cons core scope
      networkOpts = listingOptions ListNetwork
      label site via = case via of
        Just (Via vm vd _)
          | (vm, vd) /= (usModule site, usDecl site) ->
              moduleLabel paths lock vm <> ": " <> vd <> " → " <> usDecl site
        _ -> moduleLabel paths lock (usModule site) <> ": " <> usDecl site
      bounded s = [cv | cv <- usUnder s, isJust (conSecrets (cvConstraint cv))]
      -- What the constraints covering a use find of one secret given
      -- by one channel.
      checkOf s ch sc = case bounded s of
        [] -> "—"
        cvs -> case [f | cv <- cvs, (_, _, ch', sc', f) <- secretFindings core cv s, ch' == ch, sc' == sc] of
          fs
            | any isExceeds fs -> "exceeded"
            | not (null fs) -> "unproven"
            | otherwise -> "ok"
      isExceeds f = case f of
        Exceeds _ _ -> True
        Unproven _ -> False
      -- The environments a use's command string or arguments go to.
      envsOf s = [(Just (tHead t), Map.filterWithKey (\k _ -> k `elem` networkOpts) (tOpts t), tVia t) | t <- Set.toList (usTargets s)] <> [(Nothing, Map.empty, Nothing) | usDynamic s]
      entries =
        [ ((Just sc, Just ch, h, o), (label s (via <|> tvia), s, checkOf s ch sc))
        | s <- sites,
          (ch, fl, tvia0) <- channelFlows s,
          (sc, cr) <- Map.toList (flSecrets fl),
          let via = crVia cr,
          (h, o, tvia) <- case ch of
            ChEnv _ -> optionTarget s ch
            ChEnvComputed -> optionTarget s ch
            ChOption _ -> optionTarget s ch
            _ -> envsOf s,
          const True tvia0
        ]
          <> [ ((Nothing, Nothing, Nothing, Map.empty), (label s Nothing, s, if null (bounded s) then "—" else "unproven"))
             | programMarksSecrets core,
               s <- sites,
               usDynamic s
             ]
      -- The environments whose run options give a secret by a channel.
      optionTarget s ch = [(Just (tHead t), Map.filterWithKey (\k _ -> k `elem` networkOpts) (tOpts t), tVia t) | t <- Set.toList (usTargets s), Map.member ch (tSecrets t)]
      grouped = Map.fromListWith (flip (<>)) [(k, [v]) | (k, v) <- entries]
      rows =
        sortOn rowOrder
          [ SecretRow sc ch (AccessRow h o (nub (sort [b | (b, _, _) <- vs])) [x | (_, x, _) <- vs] (worstCheck [c | (_, _, c) <- vs]))
          | ((sc, ch, h, o), vs) <- Map.toList grouped
          ]
      rowOrder r = (maybe (1 :: Int) (const 0) (srSecret r), fmap (\sc -> (scModule sc, scSpan sc)) (srSecret r), kindOrder (rowKind (srEnv r)), environmentCell r, srChannel r)
      kindOrder k = case k of
        "local" -> 0 :: Int
        "dynamic" -> 2
        _ -> 1
      secretCell r = case srSecret r of
        Nothing -> "(unknown)"
        Just sc -> secretText paths lock sc
      channelCell r = case srChannel r of
        Nothing -> "(unknown)"
        Just ch -> channelText ch <> (if exposedChannel ch then " !" else "")
      environmentCell r = case arHead (srEnv r) of
        Nothing -> "(dynamic)"
        Just h ->
          shortPath (fst (headLabel h)) <> case srChannel r of
            Just (ChEnv _) -> "{env}"
            Just ChEnvComputed -> "{env}"
            Just (ChOption k) -> "{" <> k <> "}"
            _ -> ""
      networkOf r = let c = accessNetworkCell (srEnv r) in if c == "(computed)" then "(computed) !" else c
  if outputJson opts
    then printJson opts (A.toJSON (map (secretRowJson paths lock environmentCell) rows))
    else
      if null rows
        then TIO.putStrLn "no secrets are given to an environment"
        else do
          color <- colorFor (optNoColor opts) stdout
          case scope of
            Just key -> TIO.putStrLn (renderBound (coveringsOf cons key))
            Nothing -> pure ()
          let header = ["SECRET", "CHANNEL", "ENVIRONMENT", "NETWORK", "CHECK", "REQUIRED BY"]
              cells r = [plain (secretCell r), plain (channelCell r), plain (environmentCell r), plain (networkOf r), checkCell (arCheck (srEnv r)), plain (requiredCell (arBy (srEnv r)))]
          mapM_ TIO.putStrLn (renderTable color header (map cells rows))
          TIO.putStrLn ""
          TIO.putStrLn $
            plural (length rows) "row"
              <> ": "
              <> tally [if arCheck (srEnv r) == "—" then "unconstrained" else arCheck (srEnv r) | r <- rows]
  exitSuccess

-- | Where a secret originates, as 10.11 names it.
secretText :: Paths -> Maybe LockFile -> Secret -> Text
secretText paths lock sc = case scKind sc of
  SecretValue -> m <> ": " <> scName sc
  SecretKeyword -> m <> ": " <> scDecl sc <> " --" <> scName sc
  SecretPositional -> m <> ": " <> scDecl sc <> " " <> scName sc
  SecretBinding -> m <> ": " <> scDecl sc <> " " <> scName sc
  SecretCall -> m <> ":" <> T.pack (show (secretLine sc)) <> " mark_secret"
  where
    m = moduleLabel paths lock (scModule sc)

secretLine :: Secret -> Int
secretLine sc = case scSpan sc of
  Span (Position _ l _) _ -> l
  NoSpan -> 0

secretRowJson :: Paths -> Maybe LockFile -> (SecretRow -> Text) -> SecretRow -> A.Value
secretRowJson paths lock environmentCell r =
  A.object
    [ ("secret", maybe A.Null secretJson (srSecret r)),
      ("channel", maybe A.Null channelJson (srChannel r)),
      ("environment", A.String (environmentCell r)),
      ("kind", A.String (rowKind env)),
      ("network", fromMaybe A.Null (lookupKey "network" (rowJson ListNetwork False env))),
      ("check", if arCheck env == "—" then A.Null else A.String (arCheck env)),
      ("required_by", A.toJSON (arBy env))
    ]
  where
    env = srEnv r
    secretJson sc =
      A.object
        [ ("module", A.String (moduleLabel paths lock (scModule sc))),
          ("declaration", A.String (scDecl sc)),
          ("name", if scKind sc == SecretCall then A.Null else A.String (scName sc)),
          ( "kind",
            A.String $ case scKind sc of
              SecretValue -> "value"
              SecretKeyword -> "parameter"
              SecretPositional -> "parameter"
              SecretBinding -> "binding"
              SecretCall -> "mark_secret"
          ),
          ("location", A.String (moduleLabel paths lock (scModule sc) <> ":" <> T.pack (show (secretLine sc))))
        ]
    channelJson ch =
      A.object $ case ch of
        ChEnv n -> [("kind", "env"), ("name", A.String n)]
        ChEnvComputed -> [("kind", "env"), ("name", A.Null)]
        ChOption n -> [("kind", "option"), ("name", A.String n)]
        ChCommand -> [("kind", "command"), ("name", A.Null)]
        ChFile -> [("kind", "file"), ("name", A.Null)]
    lookupKey k v = case v of
      A.Object o -> KM.lookup (K.fromText k) o
      _ -> Nothing
