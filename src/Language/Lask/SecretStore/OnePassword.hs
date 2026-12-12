{-# LANGUAGE OverloadedStrings #-}

-- | The @op@ scheme (spec 9.8): 1Password, through its CLI.
--
-- A reference is 1Password's own secret reference with braces around
-- it: @{op://vault/item/field}@ is read as @op read op://vault/item/field@
-- reads it. The CLI is given the environment the run was given, and so
-- signs in as it would on its own: with @OP_SERVICE_ACCOUNT_TOKEN@, with
-- @OP_CONNECT_HOST@ and @OP_CONNECT_TOKEN@ through a Connect server, or
-- through the 1Password app.
module Language.Lask.SecretStore.OnePassword
  ( OpRef (..),
    parseOpRef,
    opProvider,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.SecretStore.Common
import Language.Lask.SecretStore.Types
import System.Exit (ExitCode (..))

-- | A parsed @op://@ reference: the vault and the item it names, for
-- the check; the CLI reads the rest.
data OpRef = OpRef
  { orVault :: Text,
    orItem :: Text,
    orField :: Text
  }
  deriving (Show, Eq)

-- | Parse the body of an @op://@ reference: @vault/item/[section/]field@,
-- with the query parameters 1Password takes, such as @?attribute=otp@.
--
-- >>> parseOpRef (T.pack "Private/GitHub/token")
-- Right (OpRef {orVault = "Private", orItem = "GitHub", orField = "token"})
-- >>> parseOpRef (T.pack "Private/db/admin/password?attribute=value")
-- Right (OpRef {orVault = "Private", orItem = "db", orField = "admin/password"})
-- >>> either (Just . seMessage) (const Nothing) (parseOpRef (T.pack "Private/GitHub"))
-- Just "malformed op reference 'Private/GitHub': it must be vault/item/field or vault/item/section/field"
parseOpRef :: Text -> Either SecretError OpRef
parseOpRef body =
  case T.splitOn "/" (fst (T.breakOn "?" body)) of
    segs@[v, i, f] | all (not . T.null) segs -> Right (OpRef v i f)
    segs@[v, i, s, f] | all (not . T.null) segs -> Right (OpRef v i (s <> "/" <> f))
    _ -> Left (SecretError EIoSecretRef ("malformed op reference '" <> body <> "': it must be vault/item/field or vault/item/section/field"))

data Mode = ServiceAccount | Connect Text | App

opProvider :: Map String String -> IO (Either SecretError SecretProvider)
opProvider env = do
  found <- findTool env "op"
  pure $ case (found, nonEmptyVar env "OP_CONNECT_HOST", nonEmptyVar env "OP_CONNECT_TOKEN") of
    (Nothing, _, _) -> Left (configError "'op' (the 1Password CLI) is not on PATH")
    (_, Just _, Nothing) -> Left (configError "OP_CONNECT_HOST is set but OP_CONNECT_TOKEN is not")
    (_, Nothing, Just _) -> Left (configError "OP_CONNECT_TOKEN is set but OP_CONNECT_HOST is not")
    (Just exe, Just host, Just _) -> Right (provider env exe (Connect host))
    (Just exe, Nothing, Nothing)
      | isJust (nonEmptyVar env "OP_SERVICE_ACCOUNT_TOKEN") -> Right (provider env exe ServiceAccount)
      | otherwise -> Right (provider env exe App)
  where
    configError = SecretError EIoSecretProvider . ("op: " <>)

provider :: Map String String -> FilePath -> Mode -> SecretProvider
provider env exe mode =
  SecretProvider
    { provScheme = "op",
      provTarget = case mode of
        ServiceAccount -> "1Password service account (op)"
        Connect host -> "1Password Connect " <> host <> " (op)"
        App -> "1Password (op)",
      provParse = \body -> (\_ -> Locator body wholeValue body) <$> parseOpRef body,
      provHealth = Nothing,
      provLogin = login,
      provProbe = \_ loc -> withRef loc probe,
      provRead = \_ loc -> withRef loc (readRef (locBody loc)),
      provRelease = \_ _ -> pure ()
    }
  where
    -- At most a minute: the 1Password app may ask the user to approve.
    op args = runTool env 60 exe args
    withRef loc k = either (pure . Left) k (parseOpRef (locBody loc))

    -- A Connect server has no account to ask about. Through the app,
    -- the CLI has no session until its first request asks the app for
    -- one, so a failed whoami is not a failed login there.
    login = case mode of
      Connect _ -> pure (Right (Session "" "Connect token (OP_CONNECT_TOKEN)"))
      _ -> do
        r <- op ["whoami", "--format", "json"]
        pure $ case r of
          Left why -> Left (unreachable why)
          Right res -> case (toolExit res, mode) of
            (ExitSuccess, _) -> Right (Session "" (whoami res))
            (ExitFailure _, App) -> Right (Session "" "no session yet: the 1Password app is asked on the first read")
            (ExitFailure _, _) -> Left (classify (toolErr res))
    whoami res =
      let o = A.decode (BL.fromStrict (TE.encodeUtf8 (toolOut res)))
          field k = case o of
            Just (A.Object m) | Just (A.String s) <- KM.lookup (AK.fromText k) m, not (T.null s) -> Just s
            _ -> Nothing
          how = case mode of
            ServiceAccount -> "service account"
            _ -> "signed in"
       in T.intercalate ", " (how : [v | Just v <- [field "url", field "email"]])

    readRef body _ = do
      r <- op ["read", "--no-newline", T.unpack ("op://" <> body)]
      pure $ case r of
        Left why -> Left (unreachable why)
        Right res -> case toolExit res of
          ExitSuccess -> Right (SecretData (Map.singleton wholeValue (toolOut res)) Nothing)
          ExitFailure _ -> Left (classify (toolErr res))

    -- The items of the vault, which the list gives without their
    -- fields: the item is looked for there, and its field is left to
    -- the read.
    probe ref = do
      r <- op ["item", "list", "--vault", T.unpack (orVault ref), "--format", "json"]
      pure $ case r of
        Left why -> Left (unreachable why)
        Right res -> case toolExit res of
          ExitFailure _ -> Left (classify (toolErr res))
          ExitSuccess ->
            case A.decode (BL.fromStrict (TE.encodeUtf8 (toolOut res))) :: Maybe [A.Object] of
              Nothing -> Left (unreachable "op item list: unexpected output")
              Just items
                | any (names (orItem ref)) items -> Right "item found (field not checked)"
                | otherwise ->
                    Left (SecretError EIoSecretNotFound ("op: no item '" <> orItem ref <> "' in vault '" <> orVault ref <> "'"))
    names item o = any (\k -> KM.lookup k o == Just (A.String item)) ["id", "title"]

    unreachable why = SecretError EIoSecretUnreachable ("op: " <> why)

-- | The code for what @op@ said when it failed.
--
-- >>> seCode (classify (T.pack "[ERROR] 2026/01/02 03:04:05 \"Nope\" isn't a vault in this account. Specify the vault with its ID or name."))
-- EIoSecretNotFound
-- >>> seMessage (classify (T.pack "[ERROR] 2026/01/02 03:04:05 You are not currently signed in. Please run `op signin --help` for instructions"))
-- "op: You are not currently signed in. Please run `op signin --help` for instructions"
classify :: Text -> SecretError
classify err = SecretError code ("op: " <> msg)
  where
    msg = stripStamp (firstLine err)
    lower = T.toLower msg
    has = (`T.isInfixOf` lower)
    code
      | any has ["isn't a vault", "isn't an item", "isn't a field", "does not have a field", "could not find", "no item found", "not found"] = EIoSecretNotFound
      | any has ["invalid secret reference", "invalid character"] = EIoSecretRef
      | any has ["signed in", "sign in", "signin", "unauthorized", "authoriz", "authenticat", "token", "forbidden", "permission", "expired", "locked"] = EIoSecretAuth
      | otherwise = EIoSecretUnreachable
    -- "[ERROR] 2026/01/02 03:04:05 message"
    stripStamp l = case T.words l of
      ("[ERROR]" : _ : _ : rest) | not (null rest) -> T.unwords rest
      _ -> l
