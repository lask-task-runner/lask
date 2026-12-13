{-# LANGUAGE OverloadedStrings #-}

-- | What the providers of several stores share: a bounded HTTP
-- manager and the description of a failed request, and running a
-- store's own command-line tool.
--
-- A tool is run with the environment the resolver was given, its
-- standard input closed and its output captured: what it prints never
-- reaches the terminal, so a value it prints is never shown.
module Language.Lask.SecretStore.Common
  ( boundedManager,
    describeHttpError,
    nonEmptyVar,
    ToolResult (..),
    findTool,
    runTool,
    firstLine,
  )
where

import Control.Exception (IOException, try)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client
import Network.HTTP.Client.TLS (tlsManagerSettings)
import System.Directory (doesFileExist, executable, getPermissions)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, searchPathSeparator, (</>))
import qualified System.Process as P
import System.Timeout (timeout)

-- | A manager that trusts the system's certificate authorities and
-- waits at most the given number of seconds for a response.
boundedManager :: Int -> IO Manager
boundedManager seconds = newManager tlsManagerSettings {managerResponseTimeout = responseTimeoutMicro (seconds * 1000000)}

-- | Why a request got no response, from the failure alone: a request
-- carries credentials, so it is never shown. The number is the seconds
-- the manager waits.
describeHttpError :: Int -> HttpException -> Text
describeHttpError seconds e = case e of
  HttpExceptionRequest _ content -> case content of
    ConnectionFailure inner -> "cannot connect: " <> T.pack (show inner)
    ConnectionTimeout -> "connection timed out"
    ResponseTimeout -> "no response within " <> T.pack (show seconds) <> " seconds"
    InternalException inner -> T.pack (show inner)
    other -> T.pack (takeWhile (/= '\n') (show other))
  InvalidUrlException url why -> "invalid URL '" <> T.pack url <> "': " <> T.pack why

-- | A variable of the environment, when it is set and not empty.
nonEmptyVar :: Map String String -> String -> Maybe Text
nonEmptyVar env k = case Map.lookup k env of
  Just v | not (null v) -> Just (T.pack v)
  _ -> Nothing

-- | A program on the @PATH@ of the given environment, as a shell would
-- find it; a name with a @/@ is taken as a path.
findTool :: Map String String -> FilePath -> IO (Maybe FilePath)
findTool env name
  | '/' `elem` name = check name
  | otherwise = firstJust [dir </> name | dir <- splitPath (Map.findWithDefault "" "PATH" env), isAbsolute dir]
  where
    splitPath p = case break (== searchPathSeparator) p of
      (d, []) -> [d]
      (d, _ : rest) -> d : splitPath rest
    firstJust [] = pure Nothing
    firstJust (p : ps) = check p >>= maybe (firstJust ps) (pure . Just)
    check p = do
      exists <- doesFileExist p
      if not exists
        then pure Nothing
        else do
          ok <- executable <$> getPermissions p
          pure (if ok then Just p else Nothing)

data ToolResult = ToolResult
  { toolExit :: ExitCode,
    toolOut :: Text,
    toolErr :: Text
  }

-- | Run a tool with the environment, for at most the given number of
-- seconds. 'Left' when it could not be started or did not finish; the
-- process is stopped then.
runTool :: Map String String -> Int -> FilePath -> [String] -> IO (Either Text ToolResult)
runTool env seconds exe args = do
  r <- try (timeout (seconds * 1000000) (P.readCreateProcessWithExitCode (P.proc exe args) {P.env = Just (Map.toList env)} ""))
  pure $ case r of
    Left e -> Left ("cannot run " <> T.pack exe <> ": " <> T.pack (show (e :: IOException)))
    Right Nothing -> Left (T.pack exe <> " did not finish within " <> T.pack (show seconds) <> " seconds")
    Right (Just (code, out, err)) -> Right (ToolResult code (T.pack out) (T.pack err))

-- | The first non-empty line of a tool's message, for a report.
--
-- >>> firstLine (T.pack "\n[ERROR] 2026/01/02 03:04:05 \"x\" isn't a vault\nmore")
-- "[ERROR] 2026/01/02 03:04:05 \"x\" isn't a vault"
firstLine :: Text -> Text
firstLine t = case filter (not . T.null) (map T.strip (T.lines t)) of
  (l : _) -> l
  [] -> "(no message)"
