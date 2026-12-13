{-# LANGUAGE OverloadedStrings #-}

-- | The @keychain@ scheme (spec 9.8): the current user's keychain —
-- on macOS through @security@, elsewhere the Secret Service (GNOME
-- Keyring, KWallet) through @secret-tool@.
--
-- A reference is @keychain://\<service\>[?account=\<account\>]@ and
-- names a generic password: on macOS by its service and account, in
-- the Secret Service by the attributes @service@ and @account@, which
-- is how @secret-tool store@ is given them. An item holds one value, so
-- there is no field.
module Language.Lask.SecretStore.Keychain
  ( KeychainRef (..),
    parseKeychainRef,
    keychainProvider,
    keychainProviderFor,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.SecretStore.Common
import Language.Lask.SecretStore.Types
import System.Exit (ExitCode (..))
import qualified System.Info

data KeychainRef = KeychainRef
  { krService :: Text,
    krAccount :: Maybe Text
  }
  deriving (Show, Eq)

-- | Parse the body of a @keychain://@ reference.
--
-- >>> parseKeychainRef (T.pack "github.com")
-- Right (KeychainRef {krService = "github.com", krAccount = Nothing})
-- >>> parseKeychainRef (T.pack "deploy/api?account=ci")
-- Right (KeychainRef {krService = "deploy/api", krAccount = Just "ci"})
-- >>> either (Just . seMessage) (const Nothing) (parseKeychainRef (T.pack "x?user=ci"))
-- Just "malformed keychain reference 'x?user=ci': the only parameter a reference takes is account"
parseKeychainRef :: Text -> Either SecretError KeychainRef
parseKeychainRef body = do
  let (service, query) = T.breakOn "?" body
  if T.null service then bad "the service is empty" else Right ()
  account <- case T.stripPrefix "?" query of
    Nothing -> Right Nothing
    Just q -> case T.stripPrefix "account=" q of
      Just a
        | T.null a -> bad "the account is empty"
        | T.any (== '&') a -> bad "the only parameter a reference takes is account"
        | otherwise -> Right (Just a)
      Nothing -> bad "the only parameter a reference takes is account"
  Right (KeychainRef service account)
  where
    bad why = Left (SecretError EIoSecretRef ("malformed keychain reference '" <> body <> "': " <> why))

-- | The provider for the operating system lask runs on.
keychainProvider :: Map String String -> IO (Either SecretError SecretProvider)
keychainProvider = keychainProviderFor System.Info.os

data Backend = MacOS FilePath | SecretService FilePath

-- | The provider as on the given operating system (@darwin@ is macOS;
-- any other uses the Secret Service).
keychainProviderFor :: String -> Map String String -> IO (Either SecretError SecretProvider)
keychainProviderFor os env = do
  let (tool, mk) = if os == "darwin" then ("security", MacOS) else ("secret-tool", SecretService)
  found <- findTool env tool
  pure $ case found of
    Nothing -> Left (SecretError EIoSecretProvider ("keychain: '" <> T.pack tool <> "' is not on PATH"))
    Just exe -> Right (provider env (mk exe))

provider :: Map String String -> Backend -> SecretProvider
provider env backend =
  SecretProvider
    { provScheme = "keychain",
      provTarget = target,
      provParse = \body -> (\_ -> Locator body wholeValue body) <$> parseKeychainRef body,
      provHealth = Nothing,
      provLogin = pure (Right (Session "" "no login: the keychains of the current user")),
      provProbe = \_ loc -> withRef loc probe,
      provRead = \_ loc -> withRef loc readItem,
      provRelease = \_ _ -> pure ()
    }
  where
    target = case backend of
      MacOS _ -> "macOS keychain (security)"
      SecretService _ -> "Secret Service (secret-tool)"
    -- At most a minute: the store may ask the user to unlock it or to
    -- allow the access.
    run exe = runTool env 60 exe
    withRef loc k = either (pure . Left) k (parseKeychainRef (locBody loc))

    readItem ref = do
      r <- case backend of
        MacOS exe -> run exe (["find-generic-password"] <> macArgs ref <> ["-w"])
        SecretService exe -> run exe (["lookup"] <> attributes ref)
      pure $ case r of
        Left why -> Left (unreachable why)
        Right res -> case toolExit res of
          ExitSuccess ->
            Right (SecretData (Map.singleton wholeValue (dropNewline (toolOut res))) Nothing)
          ExitFailure code -> Left (failure ref code res)

    probe ref = case backend of
      MacOS exe -> do
        -- Without -w, security prints the item's attributes and not its
        -- data, and asks for no access to it.
        r <- run exe (["find-generic-password"] <> macArgs ref)
        pure $ case r of
          Left why -> Left (unreachable why)
          Right res -> case toolExit res of
            ExitSuccess -> Right "found"
            ExitFailure code -> Left (failure ref code res)
      SecretService _ ->
        pure (Right "existence not checked: secret-tool cannot look an item up without reading it")

    macArgs ref = ["-s", T.unpack (krService ref)] <> maybe [] (\a -> ["-a", T.unpack a]) (krAccount ref)
    attributes ref = ["service", T.unpack (krService ref)] <> maybe [] (\a -> ["account", T.unpack a]) (krAccount ref)

    failure ref code res = case backend of
      -- errSecItemNotFound
      MacOS _
        | code == 44 -> notFound ref
        | otherwise -> SecretError EIoSecretAuth ("keychain: " <> name ref <> ": " <> firstLine (toolErr res))
      SecretService _
        | T.null (T.strip (toolErr res)) -> notFound ref
        | otherwise -> unreachable (firstLine (toolErr res))
    notFound ref = SecretError EIoSecretNotFound ("keychain: " <> name ref <> ": no such item")
    unreachable why = SecretError EIoSecretUnreachable ("keychain: " <> why)
    name ref = "service '" <> krService ref <> "'" <> maybe "" (\a -> ", account '" <> a <> "'") (krAccount ref)

-- | A tool ends what it prints with a newline the value does not have.
dropNewline :: Text -> Text
dropNewline t = maybe t id (T.stripSuffix "\n" t)
