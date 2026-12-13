{-# LANGUAGE OverloadedStrings #-}

-- | The stores spoken to through their own command-line tools (spec
-- 9.8, 11.10): @op@ through the 1Password CLI, and @keychain@ through
-- @security@ on macOS and @secret-tool@ elsewhere. Each is run here
-- against a script in its place on the @PATH@, which answers as the
-- tool does.
module Language.Lask.SecretStore.CliStoresSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.SecretStore.Keychain
import Language.Lask.SecretStore.OnePassword
import Language.Lask.Runtime.Secrets (newSecretRegistry)
import Language.Lask.SecretStore.Resolve (newSecretResolverWith, readEnvVar)
import Language.Lask.SecretStore.Types
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | A directory holding a script under the given name, which logs its
-- arguments to @calls@ in the same directory.
withTool :: FilePath -> String -> (FilePath -> IO a) -> IO a
withTool name body action = withSystemTempDirectory "secret-tool" $ \dir -> do
  let f = dir </> name
  writeFile f ("#!/bin/sh\necho \"$*\" >> " <> show (dir </> "calls") <> "\n" <> body)
  getPermissions f >>= setPermissions f . setOwnerExecutable True
  action dir

calls :: FilePath -> IO [String]
calls dir = lines <$> readFile (dir </> "calls")

fakeOp :: String
fakeOp =
  unlines
    [ "case \"$1\" in",
      "  whoami)",
      "    if [ -n \"$OP_SERVICE_ACCOUNT_TOKEN\" ]; then echo '{\"url\":\"team.1password.com\",\"user_type\":\"SERVICE_ACCOUNT\"}'; exit 0; fi",
      "    echo '[ERROR] 2026/01/01 00:00:00 account is not signed in' >&2; exit 1;;",
      "  read)",
      "    if [ \"$3\" = 'op://Private/GitHub/token' ]; then printf 'ghp_x'; exit 0; fi",
      "    if [ \"$3\" = 'op://Private/GitHub/missing' ]; then echo \"[ERROR] 2026/01/01 00:00:00 could not read secret '$3': item 'Private/GitHub' does not have a field 'missing'\" >&2; exit 1; fi",
      "    echo \"[ERROR] 2026/01/01 00:00:00 could not read secret '$3': error initializing client: You are not currently signed in.\" >&2; exit 1;;",
      "  item)",
      "    if [ \"$4\" = Private ]; then echo '[{\"id\":\"abc123\",\"title\":\"GitHub\"}]'; exit 0; fi",
      "    echo \"[ERROR] 2026/01/01 00:00:00 \\\"$4\\\" isn't a vault in this account. Specify the vault with its ID or name.\" >&2; exit 1;;",
      "esac",
      "exit 2"
    ]

opAt :: FilePath -> [(String, String)] -> IO SecretProvider
opAt dir env = opProvider (Map.fromList (("PATH", dir) : env)) >>= either (fail . show) pure

locator :: SecretProvider -> Text -> Locator
locator p body = either (error . show) id (provParse p body)

session :: Session
session = Session "" ""

readError :: SecretProvider -> Text -> IO (Maybe SecretError)
readError p body = either Just (const Nothing) <$> provRead p session (locator p body)

codeOf :: Either SecretError a -> Maybe ErrorCode
codeOf = either (Just . seCode) (const Nothing)

spec :: Spec
spec = do
  describe "the op scheme (spec 9.8)" $ do
    it "takes 1Password's own secret reference" $ do
      parseOpRef "Private/GitHub/token" `shouldBe` Right (OpRef "Private" "GitHub" "token")
      parseOpRef "Private/db/admin/password?attribute=otp" `shouldBe` Right (OpRef "Private" "db" "admin/password")
      mapM_ (\b -> codeOf (parseOpRef b) `shouldBe` Just EIoSecretRef) ["Private", "Private/GitHub", "a/b/c/d/e", "a//c"]
    it "needs op on PATH, and both halves of a Connect configuration" $ do
      fmap seMessage . either Just (const Nothing) <$> opProvider (Map.fromList [("PATH", "/nonexistent")])
        `shouldReturn` Just "op: 'op' (the 1Password CLI) is not on PATH"
      withTool "op" fakeOp $ \dir ->
        fmap seMessage . either Just (const Nothing) <$> opProvider (Map.fromList [("PATH", dir), ("OP_CONNECT_HOST", "http://c")])
          `shouldReturn` Just "op: OP_CONNECT_HOST is set but OP_CONNECT_TOKEN is not"
    it "names how it signs in" $ withTool "op" fakeOp $ \dir -> do
      sa <- opAt dir [("OP_SERVICE_ACCOUNT_TOKEN", "ops_x")]
      provTarget sa `shouldBe` "1Password service account (op)"
      fmap sessSummary <$> provLogin sa `shouldReturn` Right "service account, team.1password.com"
      connect <- opAt dir [("OP_CONNECT_HOST", "http://connect:8080"), ("OP_CONNECT_TOKEN", "t")]
      provTarget connect `shouldBe` "1Password Connect http://connect:8080 (op)"
      fmap sessSummary <$> provLogin connect `shouldReturn` Right "Connect token (OP_CONNECT_TOKEN)"
    it "does not fail the login through the app before the app is asked, and fails it for a service account" $ withTool "op" fakeOp $ \dir -> do
      app <- opAt dir []
      fmap sessSummary <$> provLogin app `shouldReturn` Right "no session yet: the 1Password app is asked on the first read"
      sa <- opAt dir [("OP_SERVICE_ACCOUNT_TOKEN", "bad")]
      writeFile (dir </> "op") ("#!/bin/sh\necho '[ERROR] 2026/01/01 00:00:00 invalid service account token' >&2; exit 1\n")
      provLogin sa >>= (`shouldBe` Just EIoSecretAuth) . codeOf
    it "reads with op read, without a trailing newline" $ withTool "op" fakeOp $ \dir -> do
      p <- opAt dir []
      fmap sdFields <$> provRead p session (locator p "Private/GitHub/token") `shouldReturn` Right (Map.fromList [("", "ghp_x")])
      calls dir `shouldReturn` ["read --no-newline op://Private/GitHub/token"]
    it "tells a missing field from a session that is not signed in, by what op says" $ withTool "op" fakeOp $ \dir -> do
      p <- opAt dir []
      codeOf <$> provRead p session (locator p "Private/GitHub/missing") `shouldReturn` Just EIoSecretNotFound
      codeOf <$> provRead p session (locator p "Work/GitHub/token") `shouldReturn` Just EIoSecretAuth
    it "probes the item in the vault's item list, without reading a field" $ withTool "op" fakeOp $ \dir -> do
      p <- opAt dir []
      provProbe p session (locator p "Private/GitHub/token") `shouldReturn` Right "item found (field not checked)"
      provProbe p session (locator p "Private/abc123/token") `shouldReturn` Right "item found (field not checked)"
      provProbe p session (locator p "Private/GitLab/token")
        `shouldReturn` Left (SecretError EIoSecretNotFound "op: no item 'GitLab' in vault 'Private'")
      provProbe p session (locator p "Nope/GitHub/token")
        `shouldReturn` Left (SecretError EIoSecretNotFound "op: \"Nope\" isn't a vault in this account. Specify the vault with its ID or name.")
      calls dir >>= (`shouldSatisfy` all (not . ("read" `T.isPrefixOf`) . T.pack))
    it "resolves a reference through the resolver" $ withTool "op" fakeOp $ \dir -> do
      sr <- newSecretResolverWith (Map.fromList [("PATH", dir), ("LASK_SECRETS", "op"), ("GH", "{op://Private/GitHub/token}")])
      reg <- newSecretRegistry
      readEnvVar reg sr "GH" `shouldReturn` Just "ghp_x"

  describe "the keychain scheme on macOS (spec 9.8)" $ do
    let fakeSecurity =
          unlines
            [ "case \"$3\" in",
              "  github.com) case \"$*\" in *-w) echo 'pw-1';; *) echo 'keychain: \"/x/login.keychain-db\"';; esac; exit 0;;",
              "  locked) echo 'security: SecKeychainSearchCopyNext: User interaction is not allowed.' >&2; exit 36;;",
              "esac",
              "echo 'security: SecKeychainSearchCopyNext: The specified item could not be found in the keychain.' >&2",
              "exit 44"
            ]
        mac dir = keychainProviderFor "darwin" (Map.fromList [("PATH", dir)]) >>= either (fail . show) pure
    it "takes a service and an optional account" $ do
      parseKeychainRef "github.com?account=me" `shouldBe` Right (KeychainRef "github.com" (Just "me"))
      mapM_ (\b -> codeOf (parseKeychainRef b) `shouldBe` Just EIoSecretRef) ["?account=me", "s?account=", "s?user=me", "s?account=a&b=c"]
    it "needs security on PATH" $
      fmap seMessage . either Just (const Nothing) <$> keychainProviderFor "darwin" (Map.fromList [("PATH", "/nonexistent")])
        `shouldReturn` Just "keychain: 'security' is not on PATH"
    it "reads a generic password, without the newline security prints" $ withTool "security" fakeSecurity $ \dir -> do
      p <- mac dir
      provTarget p `shouldBe` "macOS keychain (security)"
      fmap sdFields <$> provRead p session (locator p "github.com?account=me") `shouldReturn` Right (Map.fromList [("", "pw-1")])
      calls dir `shouldReturn` ["find-generic-password -s github.com -a me -w"]
    it "probes without -w, which reads no data" $ withTool "security" fakeSecurity $ \dir -> do
      p <- mac dir
      provProbe p session (locator p "github.com") `shouldReturn` Right "found"
      calls dir `shouldReturn` ["find-generic-password -s github.com"]
    it "tells a missing item from a keychain that refuses" $ withTool "security" fakeSecurity $ \dir -> do
      p <- mac dir
      readError p "gone" `shouldReturn` Just (SecretError EIoSecretNotFound "keychain: service 'gone': no such item")
      codeOf <$> provRead p session (locator p "locked") `shouldReturn` Just EIoSecretAuth

  describe "the keychain scheme on the Secret Service (spec 9.8)" $ do
    let fakeSecretTool =
          unlines
            [ "if [ \"$*\" = 'lookup service github.com account ci' ]; then printf 'pw-2'; exit 0; fi",
              "if [ \"$3\" = nobus ]; then echo 'secret-tool: Cannot autolaunch D-Bus without X11 $DISPLAY' >&2; fi",
              "exit 1"
            ]
        linux dir = keychainProviderFor "linux" (Map.fromList [("PATH", dir)]) >>= either (fail . show) pure
    it "looks the item up by its service and account attributes" $ withTool "secret-tool" fakeSecretTool $ \dir -> do
      p <- linux dir
      provTarget p `shouldBe` "Secret Service (secret-tool)"
      fmap sdFields <$> provRead p session (locator p "github.com?account=ci") `shouldReturn` Right (Map.fromList [("", "pw-2")])
    it "tells a missing item from a Secret Service it cannot reach" $ withTool "secret-tool" fakeSecretTool $ \dir -> do
      p <- linux dir
      codeOf <$> provRead p session (locator p "gone") `shouldReturn` Just EIoSecretNotFound
      readError p "nobus" `shouldReturn` Just (SecretError EIoSecretUnreachable "keychain: secret-tool: Cannot autolaunch D-Bus without X11 $DISPLAY")
    it "does not probe, since it cannot look up without reading" $ withTool "secret-tool" fakeSecretTool $ \dir -> do
      p <- linux dir
      provProbe p session (locator p "github.com") `shouldReturn` Right "existence not checked: secret-tool cannot look an item up without reading it"
