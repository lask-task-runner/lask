{-# LANGUAGE OverloadedStrings #-}

-- | The files a recipe's build is given (spec 10.2, 10.3).
--
-- A build sees the files the recipe's @inputs@ name and no others, and
-- the image's tag covers their contents. Both come from the one reading
-- here: what is hashed is what the engine is handed, so a file a build
-- could copy without its content being in the tag does not exist.
module Language.Lask.Runtime.BuildContext
  ( contextHash,
    stageContext,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (forM_, unless)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Language.Lask.Deps.Hash (hashBytes)
import System.Directory (canonicalizePath, createDirectoryIfMissing, createFileLink, getSymbolicLinkTarget, listDirectory)
import System.FilePath (normalise, splitDirectories, takeDirectory, (</>))
import System.Posix.Files (fileMode, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, ownerExecuteMode, setFileMode)

-- | One file of a build context. A link is never followed: it is its
-- target's text, as the engine copies it.
data Entry
  = -- | A file, and whether it is executable. The rest of its mode is
    -- the machine's umask, not the project's.
    File Bool
  | Link

-- | The hash of the files the inputs name, or why they cannot be read.
contextHash :: FilePath -> [Text] -> IO (Either Text Text)
contextHash root inputs = visit root inputs (\_ _ _ -> pure ())

-- | Copy the files the inputs name into a directory, and give the hash
-- of what was copied.
stageContext :: FilePath -> [Text] -> FilePath -> IO (Either Text Text)
stageContext root inputs dest = visit root inputs $ \rel entry bytes -> do
  let to = dest </> rel
      -- Every directory on the way, so that its mode is not the umask's.
      dirs = scanl1 (</>) (filter (/= ".") (splitDirectories (takeDirectory rel)))
  createDirectoryIfMissing True (takeDirectory to)
  forM_ dirs $ \d -> setFileMode (dest </> d) 0o755
  case entry of
    Link -> do
      target <- getSymbolicLinkTarget (root </> rel)
      createFileLink target to
    File executable -> do
      BS.writeFile to bytes
      setFileMode to (if executable then 0o755 else 0o644)

-- | Read every file the inputs name, in path order, handing each to an
-- action, and hash them: for each its path, its kind and its content.
visit :: FilePath -> [Text] -> (FilePath -> Entry -> BS.ByteString -> IO ()) -> IO (Either Text Text)
visit root inputs act = do
  r <- try $ do
    canonicalRoot <- canonicalizePath root
    entries <- Map.unions <$> mapM (named canonicalRoot . T.unpack) inputs
    hashes <- mapM one (Map.toAscList entries)
    pure (hashBytes (BS.concat hashes))
  pure $ case r of
    Left e -> Left (T.pack (show (e :: IOException)))
    Right h -> Right h
  where
    one (rel, entry) = do
      bytes <- case entry of
        File _ -> BS.readFile (root </> rel)
        Link -> TE.encodeUtf8 . T.pack <$> getSymbolicLinkTarget (root </> rel)
      act rel entry bytes
      let kind = case entry of
            File False -> "f"
            File True -> "x"
            Link -> "l"
      pure (BS.concat [SHA256.hash (TE.encodeUtf8 (T.pack rel)), kind, SHA256.hash bytes])

    -- An input reached through a link that leads out of the context
    -- would bring in what the project's tree does not hold.
    named canonicalRoot input = do
      let rel = normalise input
      parent <- canonicalizePath (if rel == "." then root else takeDirectory (root </> rel))
      unless (splitDirectories canonicalRoot `isPrefixOf` splitDirectories parent) $
        ioError (userError ("'" <> input <> "' leads out of the build context"))
      walk rel

    walk :: FilePath -> IO (Map FilePath Entry)
    walk rel = do
      -- "." itself may be a link: the context is what it leads to.
      st <- getSymbolicLinkStatus (if rel == "." then root </> "." else root </> rel)
      case () of
        _
          | isSymbolicLink st -> pure (Map.singleton rel Link)
          | isDirectory st -> do
              names <- listDirectory (root </> rel)
              Map.unions <$> mapM (\n -> walk (if rel == "." then n else rel </> n)) (filter (/= ".git") names)
          | isRegularFile st -> pure (Map.singleton rel (File (fileMode st .&. ownerExecuteMode /= 0)))
          | otherwise -> ioError (userError ("'" <> rel <> "' is not a file, a directory or a symbolic link"))
