{-# LANGUAGE OverloadedStrings #-}

-- | The run-time cross-check of access constraints (spec 10.11): just
-- before a use runs, what it is actually given is read back — for a
-- container, from the arguments of the engine client's @run@ — and
-- held to every constraint that covers it there. Static verification
-- has already shown that it stays within them, so a use that does not
-- is a use static verification missed: a bug in lask, which is refused
-- rather than run.
--
-- The constraints that cover a use at run time are those of the
-- declarations whose code is being evaluated when it runs: each
-- function call in progress, and the declaration that writes the
-- lambda being run (see "Language.Lask.Runtime.Eval").
module Language.Lask.Runtime.Guard
  ( -- * Guards
    Bound (..),
    Guard (..),
    noGuard,
    guardActive,
    guardWith,

    -- * Checking
    WithinMissed (..),
    guardRun,
    guardObserved,
    guardHost,
    guardAccess,
    observedAccess,
  )
where

import Control.Exception (Exception, throwIO)
import Data.List (isPrefixOf)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Access
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.Runtime.Value (LaskFailure, runtimeFailure)
import System.FilePath (isRelative, makeRelative, splitDirectories)

-- Guards ------------------------------------------------------------------

-- | One term of a constraint that covers code (spec 5, 10.11): as it is
-- written, what it covers, and what it bounds.
data Bound = Bound
  { -- | @within Sealed@, or @within { outbound: false }@.
    bdTerm :: Text,
    -- | @main.lask: build@, or @module main.lask@.
    bdCovered :: Text,
    bdConstraint :: Constraint
  }
  deriving (Show, Eq, Ord)

-- | The constraints that cover what is being evaluated, and the
-- declared functions it is evaluated in, innermost first.
data Guard = Guard
  { gdBounds :: Set Bound,
    gdTrail :: [Text]
  }
  deriving (Show)

-- | Covered by nothing.
noGuard :: Guard
noGuard = Guard Set.empty []

-- | Whether anything covers a use: a guard with no bound checks
-- nothing.
guardActive :: Guard -> Bool
guardActive = not . Set.null . gdBounds

-- | The guard of code a declaration covers, entered from code this
-- guard covers: the bounds of both, and the function entered, if it is
-- one that is named.
guardWith :: [Bound] -> Maybe Text -> Guard -> Guard
guardWith bs name g =
  Guard
    (if null bs then gdBounds g else gdBounds g <> Set.fromList bs)
    (maybe id (:) name (gdTrail g))

-- Checking ----------------------------------------------------------------

-- | A use that is not within a constraint covering it at run time. It
-- is not a 'LaskFailure' as such, so that neither @try@ nor @recover@
-- catches it: a program does not go on past a bug of lask.
newtype WithinMissed = WithinMissed LaskFailure
  deriving (Show)

instance Exception WithinMissed

-- | Hold an access set to every bound of the guard.
guardAccess :: Guard -> AccessSet -> IO ()
guardAccess g a =
  case [(b, f) | b <- Set.toList (gdBounds g), f <- checkAccess (bdConstraint b) a] of
    [] -> pure ()
    (b, f) : _ -> throwIO (WithinMissed (missed g b (detail f)))
  where
    detail f = case f of
      Exceeds k why -> (why, Just k)
      Unproven k -> ("what the engine is given cannot be read", Just k)

-- | A use in @#local@, which reaches the whole host (spec 10.11).
guardHost :: Guard -> IO ()
guardHost g
  | guardActive g = guardAccess g (HostAccess "#local reaches the whole host")
  | otherwise = pure ()

-- | A container run, by the arguments of the engine client's @run@,
-- given the base directory, for a container placed with an egress
-- proxy (10.12) the network it is placed on and the entries it lists,
-- and the paths given @"none"@ that the host does not have.
guardRun :: Guard -> FilePath -> Maybe (Text, [EgressEntry]) -> [Text] -> [String] -> IO ()
guardRun g base egress absent argv
  | not (guardActive g) = pure ()
  | otherwise = guardObserved g (observedAccess base egress absent argv)

-- | Hold what 'observedAccess' read to every bound of the guard: an
-- argument it could not account for exceeds them all.
guardObserved :: Guard -> Either Text AccessSet -> IO ()
guardObserved g observed
  | not (guardActive g) = pure ()
  | otherwise = case observed of
      Right a -> guardAccess g a
      Left why -> case Set.toList (gdBounds g) of
        b : _ -> throwIO (WithinMissed (missed g b (why, Nothing)))
        [] -> pure ()

-- | The failure of a use that is not within a bound: what it reaches,
-- and the component that exceeds the bound, if one does.
missed :: Guard -> Bound -> (Text, Maybe Text) -> LaskFailure
missed g b (why, component) =
  runtimeFailure ERuntimeWithinMissed $
    why
      <> ", which "
      <> bdTerm b
      <> " of "
      <> bdCovered b
      <> " does not allow"
      <> maybe "" (\k -> " (" <> k <> ")") component
      <> trail
      <> "; static verification should have refused it (10.11), so this is a bug in lask: please report it at https://github.com/lask-task-runner/lask/issues"
  where
    trail = case gdTrail g of
      [] -> ""
      fs -> ", reached through " <> T.intercalate " → " (reverse fs)

-- | The access set of a container run (spec 10.11), read from the
-- arguments of the engine client's @run@ as 'Language.Lask.Runtime.Container.runArgs'
-- writes them, with no regard to the run options they were made from.
-- A path given @"none"@ that the host does not have is not mounted,
-- since there is nothing to hide (10.2): the run options name those,
-- and they are read as hidden, as static verification reads them. An
-- argument it cannot account for is 'Left': one that may reach past
-- the container in a way no access set has a place for.
--
-- >>> observedAccess "/p" Nothing [] ["run", "--rm", "--mount", "type=bind,source=/p,target=/work,readonly", "-w", "/work", "--network", "none", "alpine", "true"]
-- Right (AccessSet (Just [(".",ModeRo)]) (Just []) (Just (NetReach NetNone (Just "none"))) (Just []))
-- >>> observedAccess "/p" Nothing [] ["run", "--mount", "type=bind,source=/p,target=/work", "--mount", "type=bind,source=/p/dist,target=/work/dist", "--mount", "type=tmpfs,destination=/work/.git", "alpine"]
-- Right (AccessSet (Just [(".",ModeRw),(".git",ModeNone),("dist",ModeRw)]) (Just []) (Just (NetReach NetDefault Nothing)) (Just []))
-- >>> observedAccess "/p" Nothing [".env"] ["run", "--mount", "type=bind,source=/p,target=/work", "alpine"]
-- Right (AccessSet (Just [(".",ModeRw),(".env",ModeNone)]) (Just []) (Just (NetReach NetDefault Nothing)) (Just []))
-- >>> observedAccess "/p" Nothing [] ["run", "--volume", "/var/run/docker.sock:/s", "alpine"]
-- Right (HostAccess "the volume \"/var/run/docker.sock\" gives what the host has")
-- >>> observedAccess "/p" Nothing [] ["run", "--privileged", "alpine"]
-- Left "the engine is given --privileged, which no access set has a place for"
observedAccess :: FilePath -> Maybe (Text, [EgressEntry]) -> [Text] -> [String] -> Either Text AccessSet
observedAccess base egress absent argv = case argv of
  "run" : rest -> go rest [] [] [] []
  _ -> Left "the engine is not given a run"
  where
    -- Mounts, volumes, networks and published ports, in reverse.
    go xs ms vs ns ps = case xs of
      f : v : more
        | f == "--mount" -> go more (v : ms) vs ns ps
        | f == "--volume" -> go more ms (v : vs) ns ps
        | f == "--network" -> go more ms vs (v : ns) ps
        | f == "--publish" -> go more ms vs ns (v : ps)
        | f `elem` valued -> go more ms vs ns ps
      f : more
        | f `elem` switches -> go more ms vs ns ps
        | "-" `isPrefixOf` f -> Left ("the engine is given " <> T.pack f <> ", which no access set has a place for")
      _ : _ -> finish (reverse ms) (reverse vs) (reverse ns) (reverse ps)
      [] -> Left "the engine is given no image"

    -- What 'runArgs' gives that stays inside the container, or only
    -- names it.
    valued =
      [ "--name", "-w", "--entrypoint", "--env-file", "--label", "--env",
        "--memory", "--memory-swap", "--memory-reservation", "--cpus", "--cpu-shares",
        "--cpuset-cpus", "--cpuset-mems", "--pids-limit", "--shm-size", "--blkio-weight",
        "--ulimit", "--user", "--platform", "--hostname", "--tmpfs", "--cap-drop",
        "--dns", "--dns-search", "--add-host"
      ]
    switches = ["--rm", "--pull=never", "-i", "-t", "--init", "--read-only"]

    finish ms vs ns ps = do
      mounts <- mapM mount ms
      let baseTarget = case [t | BindAt src t _ <- mounts, src == base] of
            t : _ -> Just t
            [] -> Nothing
          keyOf src
            | src == base = Just "."
            | otherwise =
                let rel = makeRelative base src
                 in if isRelative rel && ".." `notElem` splitDirectories rel then Just (T.pack rel) else Nothing
          under t = case baseTarget of
            Just bt | Just rest <- T.stripPrefix (bt <> "/") t, not (T.null rest) -> Just rest
            _ -> Nothing
          -- What the mounts of the base directory give each path.
          binds = [(k, if ro then ModeRo else ModeRw) | BindAt src _ ro <- mounts, src /= "/dev/null", Just k <- [keyOf src]]
          hidden = [(k, ModeNone) | m <- mounts, Just k <- [hiddenKey under m]]
          -- A bind of anything else is a volume.
          others = [Volume (VolumeHost (normalizePath (T.pack src))) t (if ro then ModeRo else ModeRw) | BindAt src t ro <- mounts, keyOf src == Nothing, not (isHide under src t ro)]
          gone = [(k, ModeNone) | k <- absent, k `notElem` map fst (binds <> hidden)]
          table = (if "." `elem` map fst binds then [] else [(".", ModeNone)]) <> binds <> hidden <> gone
      files <- either (\e -> Left ("the mounts of the base directory do not read as a table: " <> e)) Right (accessTable [(k, modeText m) | (k, m) <- table])
      let volumes = mapMaybe (parseVolume . T.pack) vs <> others
      net <- network ns
      let published = map (parsePublish . T.pack) ps
      Right $ case filter (hostEquivalent . volSource) volumes of
        v : _ -> HostAccess ("the volume \"" <> volumeSourceText (volSource v) <> "\" gives what the host has")
        [] -> AccessSet (Just files) (Just volumes) (Just net) (Just published)

    network ns = case ns of
      [] -> Right (NetReach NetDefault Nothing)
      [n]
        | Just (inside, es) <- egress, T.pack n == inside -> Right (NetEgress es)
        | otherwise -> Right (NetReach (classifyNetwork (Just (T.pack n))) (Just (T.pack n)))
      _ -> Left "the engine is given more than one network"

-- | One @--mount@ as 'Language.Lask.Runtime.Container.mountArgs' writes it.
data Mount = BindAt FilePath Text Bool | TmpfsAt Text

mount :: String -> Either Text Mount
mount m =
  let fields = T.splitOn "," (T.pack m)
      kv k = case [v | f <- fields, Just v <- [T.stripPrefix (k <> "=") f]] of
        v : _ -> Just v
        [] -> Nothing
   in case kv "type" of
        Just "bind"
          | Just src <- kv "source", Just t <- kv "target" -> Right (BindAt (T.unpack src) t ("readonly" `elem` fields))
        Just "tmpfs"
          | Just t <- kv "destination" -> Right (TmpfsAt t)
        _ -> Left ("the engine is given --mount " <> T.pack m <> ", which no access set has a place for")

-- | A path of the base directory a mount hides (spec 10.2): an empty
-- @tmpfs@ over a directory, or @/dev/null@ over a file, read-only.
hiddenKey :: (Text -> Maybe Text) -> Mount -> Maybe Text
hiddenKey under m = case m of
  TmpfsAt t -> under t
  BindAt "/dev/null" t True -> under t
  _ -> Nothing

isHide :: (Text -> Maybe Text) -> FilePath -> Text -> Bool -> Bool
isHide under src t ro = src == "/dev/null" && ro && under t /= Nothing
