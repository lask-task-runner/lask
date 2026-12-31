{-# LANGUAGE OverloadedStrings #-}

-- | Container images built from a recipe (spec 10.2, 10.3).
--
-- A recipe environment names a Dockerfile and a build context inside
-- the module tree. The image it denotes is content-addressed by a
-- recipe hash, so a changed recipe is a different image and cannot
-- reuse a cached one. Building is never implicit: @check@ \/ @run@ \/
-- @eval@ \/ @envs@ resolve the tag and report @E-IO-IMAGE-MISSING@
-- when it is absent, and only @sync@ materializes it (spec 10.3).
module Language.Lask.Runtime.Image
  ( Recipe (..),
    recipeSource,
    recipeInputs,
    recipeHash,
    recipeTag,
    imageExists,
    daemonReachable,
    absentImage,
    buildRecipe,
    repositoryOf,
    writtenDigest,
    pinnedRef,
    pullImage,
    registryDigest,
    ImagePins,
    lockPins,
    lockedPins,
    unlockedPins,
    resolveRegistry,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Language.Lask.Deps.Cache (resolveInBase)
import Language.Lask.Deps.Hash (hashBytes)
import Language.Lask.Deps.Lock (LockImage (..))
import Language.Lask.ErrorCode (ErrorCode (EIoEnvResolve, EIoImageMissing))
import Language.Lask.Runtime.BuildContext (contextHash, stageContext)
import Language.Lask.Runtime.Container (BuildSpec (..), ContainerBackend (..))
import Language.Lask.Runtime.Value (LaskFailure, ioFailure)
import System.Directory (createDirectory)
import System.FilePath (dropTrailingPathSeparator, normalise, (</>))
import System.IO.Temp (withSystemTempDirectory)

-- | A recipe environment (spec 10.2): the Dockerfile and the image
-- options that decide what it builds, every one of them a literal of
-- the head it was written with (6.7). Paths are relative to the
-- program's base directory.
data Recipe = Recipe
  { rcDockerfile :: Text,
    rcContext :: Text,
    -- | The files of the context the build is given, relative to it, as
    -- 'recipeInputs' leaves them.
    rcInputs :: [Text],
    -- | In name order.
    rcBuildArgs :: [(Text, Text)],
    rcPlatform :: Maybe Text,
    -- | @build_network@: @"none"@ builds with no network; 'Nothing'
    -- (or @"default"@) with the engine's default one (spec 10.3).
    rcNetwork :: Maybe Text
  }
  deriving (Show, Eq, Ord)

-- | A recipe path as a head writes it (spec 6.7): relative paths with a
-- leading @./@. A recipe of a dependency cached outside the project is
-- shown by its absolute path, which no head could name.
recipeSource :: Text -> Text
recipeSource df
  | "/" `T.isPrefixOf` df = df
  | otherwise = "./" <> df

-- | The inputs of a recipe, as written, in the form every reading of
-- them shares: normalized, in order, each once.
recipeInputs :: [Text] -> [Text]
recipeInputs = Set.toAscList . Set.fromList . map (T.pack . dropTrailingPathSeparator . normalise . T.unpack)

-- | The hash of a recipe as it is declared, which the lock records:
-- the Dockerfile's contents, the context path, the paths of its inputs,
-- the build arguments, the platform and a build with no network (spec
-- 10.3). What the inputs contain is left to the image's own tag
-- ('recipeTag'): the lock would otherwise be stale at every change of a
-- file that is already under version control beside it.
--
-- An option that is not given adds nothing, so the hash of a recipe
-- does not move when lask learns a new one.
recipeHash :: FilePath -> Recipe -> IO (Either Text Text)
recipeHash baseDir r = fmap (`declaredHash` r) <$> readDockerfile baseDir r

declaredHash :: BS.ByteString -> Recipe -> Text
declaredHash bytes (Recipe _ context inputs buildArgs platform network) =
  "lask/" <> T.replace "sha256-" "" (hashBytes (bytes <> TE.encodeUtf8 rest))
  where
    rest = "\0" <> context <> buildArgKey buildArgs <> platformKey <> networkKey <> inputsKey
    platformKey = maybe "" ("\0platform=" <>) platform
    networkKey = if network == Just "none" then "\0network=none" else ""
    inputsKey = T.concat ["\0input=" <> i | i <- inputs]

-- | The content-addressed tag of the image a recipe builds,
-- @lask\/\<hash\>@: the recipe as declared, and the contents of its
-- inputs (spec 10.3). A changed input is thereby another image, and a
-- project never runs one built from other contents, by itself earlier
-- or by another project with the same Dockerfile.
recipeTag :: FilePath -> Recipe -> IO (Either Text Text)
recipeTag baseDir r = do
  file <- readDockerfile baseDir r
  case file of
    Left e -> pure (Left e)
    Right bytes -> do
      dir <- resolveInBase baseDir (T.unpack (rcContext r))
      either (Left . inputsUnread r) (Right . imageTag bytes r) <$> contextHash dir (rcInputs r)

imageTag :: BS.ByteString -> Recipe -> Text -> Text
imageTag bytes r contents =
  "lask/" <> T.replace "sha256-" "" (hashBytes (TE.encodeUtf8 (declaredHash bytes r <> "\0contents=" <> contents)))

readDockerfile :: FilePath -> Recipe -> IO (Either Text BS.ByteString)
readDockerfile baseDir r = do
  file <- resolveInBase baseDir (T.unpack (rcDockerfile r))
  got <- try (BS.readFile file)
  pure $ case got of
    Left e -> Left ("cannot read Dockerfile '" <> rcDockerfile r <> "': " <> T.pack (show (e :: IOException)))
    Right bytes -> Right bytes

inputsUnread :: Recipe -> Text -> Text
inputsUnread r e = "cannot read the inputs of recipe '" <> rcDockerfile r <> "': " <> e

-- | Build arguments in name order, so the hash does not depend on the
-- order they were written in.
buildArgKey :: [(Text, Text)] -> Text
buildArgKey buildArgs = T.concat ["\0" <> k <> "=" <> v | (k, v) <- sortOn fst buildArgs]

-- | Whether the container engine answers, asked once and read only;
-- the reason when it does not.
daemonReachable :: ContainerBackend -> IO (Either Text ())
daemonReachable = cbReachable

-- | The failure for an image the engine was not found to hold: the
-- image is missing, unless the engine itself cannot be reached, which
-- @lask sync@ would not mend (spec 10.4, 14.6).
absentImage :: ContainerBackend -> Text -> IO LaskFailure
absentImage backend missing = do
  reach <- cbReachable backend
  pure $ case reach of
    Left e -> ioFailure EIoEnvResolve ("cannot reach " <> cbDaemon backend <> ": " <> e)
    Right () -> ioFailure EIoImageMissing missing

-- | Whether the image is in the engine's store.
imageExists :: ContainerBackend -> Text -> IO Bool
imageExists = cbImageExists

-- | Build a recipe into its content-addressed tag. No host mount, no
-- privileged mode, no host networking (spec 10.3).
--
-- The engine is given a directory of its own holding the Dockerfile and
-- the recipe's inputs, and nothing else, so a @COPY@ of a file the
-- recipe does not declare fails instead of building an image whose tag
-- does not cover it. No @.dockerignore@ is in effect either, unless it
-- is an input.
--
-- The build's steps are reported as they run: @[3/6] RUN apk add ...@.
buildRecipe :: ContainerBackend -> (Text -> IO ()) -> FilePath -> Recipe -> Text -> IO (Either Text ())
buildRecipe backend report baseDir r tag = do
  file <- readDockerfile baseDir r
  case file of
    Left e -> pure (Left e)
    Right bytes -> do
      from <- resolveInBase baseDir (T.unpack (rcContext r))
      done <- try . withSystemTempDirectory "lask-build" $ \dir -> do
        let dockerfile = dir </> "Dockerfile"
            context = dir </> "context"
        BS.writeFile dockerfile bytes
        createDirectory context
        staged <- stageContext from (rcInputs r) context
        case staged of
          Left e -> pure (Left (inputsUnread r e))
          Right contents
            | imageTag bytes r contents /= tag ->
                pure (Left ("recipe '" <> rcDockerfile r <> "' or its inputs changed while it was being built; run 'lask sync' again"))
            | otherwise ->
                either (Left . explain bytes) Right
                  <$> cbBuild backend report (BuildSpec dockerfile context tag (sortOn fst (rcBuildArgs r)) (rcPlatform r) (rcNetwork r == Just "none"))
      pure $ case done of
        Left e -> Left ("cannot prepare the build of recipe '" <> rcDockerfile r <> "': " <> T.pack (show (e :: IOException)))
        Right built -> built
  where
    -- The engines word a missing file differently, and none can say
    -- that it is there but undeclared.
    explain bytes e
      | copiesFromContext (TE.decodeUtf8With lenientDecode bytes) =
          e <> "\nnote: a build is given only the files the recipe's 'inputs' name, as #./Dockerfile(inputs = [\"package.json\"]) (spec 10.2)"
      | otherwise = e

-- | Whether a Dockerfile copies a file of its context. Read only to
-- word a failed build: nothing is decided by it.
copiesFromContext :: Text -> Bool
copiesFromContext = any copies . T.lines
  where
    copies l = case T.words l of
      w : args -> T.toUpper w `elem` ["COPY", "ADD"] && not (any ("--from=" `T.isPrefixOf`) args)
      [] -> False

-- Registry references (spec 10.3) ---------------------------------------------

-- | The repository a registry reference names: the reference without
-- its tag or digest. The tag separator is the last @:@ of the last path
-- segment, so a registry port — @localhost:5000/app:1@ — is kept.
repositoryOf :: Text -> Text
repositoryOf ref =
  let (dir, lastSeg) = T.breakOnEnd "/" ref
      base = T.takeWhile (/= '@') lastSeg
      name = case T.breakOnEnd ":" base of
        ("", _) -> base
        (pre, _) -> T.dropEnd 1 pre
   in dir <> name

-- | The digest a reference is written with, as in
-- @alpine\@sha256:...@; a reference written with a tag has none.
writtenDigest :: Text -> Maybe Text
writtenDigest ref = case T.breakOn "@" ref of
  (_, rest) | not (T.null rest) -> Just (T.drop 1 rest)
  _ -> Nothing

-- | The reference that names exactly one image: the repository at a
-- digest. The daemon resolves it by content, whatever the tag names
-- today.
pinnedRef :: Text -> Text -> Text
pinnedRef ref digest = repositoryOf ref <> "@" <> digest

-- | Pull a reference. The one network access a registry image needs,
-- made only by @sync@ (spec 10.3, 11.7).
--
-- With a platform, that platform's variant of the image is pulled.
-- Progress is reported as the engine gives it, such as @layers 4/9@.
pullImage :: ContainerBackend -> (Text -> IO ()) -> Maybe Text -> Text -> IO (Either Text ())
pullImage = cbPull

-- | The registry digest of a local image, read from the repository
-- digests the engine records for it. The one recorded for the
-- reference's own repository is taken; the familiar and the qualified
-- spelling of a Docker Hub name (@alpine@, @docker.io/library/alpine@)
-- count as one.
registryDigest :: ContainerBackend -> Text -> IO (Either Text Text)
registryDigest backend ref = do
  r <- cbRepoDigests backend ref
  pure $ case r of
    Left e -> Left e
    Right ds ->
      case [T.drop 1 d | rd <- ds, let (repo, d) = T.breakOn "@" rd, normal repo == normal (repositoryOf ref)] of
        (d : _) -> Right d
        [] -> Left ("'" <> ref <> "' has no registry digest; it was not pulled from a registry")
  where
    normal r = stripPrefix "library/" (stripPrefix "docker.io/" r)
    stripPrefix p r = maybe r id (T.stripPrefix p r)

-- | How the registry references of a running program resolve (spec
-- 10.4).
data ImagePins
  = -- | Through the lock only. Every reference a program can carry was
    -- written as a head (6.7), so one the lock does not pin means the
    -- lock is behind the program. Nothing is pulled: an image that is
    -- not on the daemon is @E-IO-IMAGE-MISSING@. The images found
    -- present are remembered, so a loop does not ask the daemon again.
    Locked (Map Text Text) (IORef (Set Text))
  | -- | Through the lock where it pins the reference, and otherwise as
    -- written, leaving the daemon to pull. The REPL resolves this way:
    -- it is not one of the subcommands 10.3 forbids to pull.
    Unlocked (Map Text Text)

-- | Each registry reference a lock pins, to the image it names.
lockPins :: Map Text LockImage -> Map Text Text
lockPins images =
  Map.fromList
    [ (ref, pinnedRef ref digest)
    | LockImage "registry" (Just ref) _ (Just digest) _ <- Map.elems images
    ]

-- | Pins for @run@, @eval@, @cmd@ and @envs@: each pinned reference to
-- the image it names.
lockedPins :: Map Text Text -> IO ImagePins
lockedPins pinned = Locked pinned <$> newIORef Set.empty

unlockedPins :: Map Text Text -> ImagePins
unlockedPins = Unlocked

-- | The image a registry reference runs as (spec 10.4).
--
-- A reference the lock pins runs as the pinned image, and one written
-- with a digest pins itself. Any other means that @lask sync@ has
-- not run since the reference was written.
resolveRegistry :: ContainerBackend -> ImagePins -> Text -> IO (Either LaskFailure Text)
resolveRegistry backend pins ref = case pins of
  Unlocked pinned -> pure (Right (Map.findWithDefault ref ref pinned))
  Locked pinned seen -> case Map.lookup ref pinned <|> (ref <$ writtenDigest ref) of
    Just image -> do
      known <- Set.member image <$> readIORef seen
      ok <- if known then pure True else imageExists backend image
      if ok
        then do
          atomicModifyIORef' seen (\s -> (Set.insert image s, ()))
          pure (Right image)
        else
          Left
            <$> absentImage
              backend
              ("image '" <> ref <> "' (pinned as " <> image <> ") is not on " <> cbDaemon backend <> "; run 'lask sync'")
    Nothing ->
      pure . Left . ioFailure EIoImageMissing $
        "image '" <> ref <> "' is not pinned in lask.lock.json; run 'lask sync'"
