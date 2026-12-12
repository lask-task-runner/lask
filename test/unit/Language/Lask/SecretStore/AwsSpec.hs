{-# LANGUAGE OverloadedStrings #-}

-- | The @aws-sm@ and @aws-ssm@ providers (spec 9.8, 11.10) against a
-- server that answers each action as the example scripts it, named by
-- @AWS_ENDPOINT_URL@ as the AWS SDKs take it: where the credentials
-- come from, and how each answer of each stage is read.
module Language.Lask.SecretStore.AwsSpec (spec) where

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.SecretStore.Aws
import Language.Lask.Runtime.Secrets (newSecretRegistry)
import Language.Lask.SecretStore.Resolve (newSecretResolverWith, readEnvVar)
import Language.Lask.SecretStore.Types
import Network.HTTP.Types (mkStatus)
import Network.Wai (rawPathInfo, requestHeaders, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | A request as the server saw it: the action (the JSON protocol's
-- target, the query protocol's @Action@, or the method and path of
-- anything else), its body and its headers.
data Seen = Seen
  { seenAction :: Text,
    seenBody :: Text,
    seenHeaders :: [(Text, Text)]
  }

-- | Serve a script — the answer to each action, and 404 to anything
-- else — and give the action the address and the requests made.
withAws :: [(Text, (Int, BL.ByteString))] -> (String -> IORef [Seen] -> IO a) -> IO a
withAws script action = do
  seen <- newIORef []
  let app req respond = do
        body <- TE.decodeUtf8 . BL.toStrict <$> strictRequestBody req
        let headers = [(TE.decodeUtf8 (CI.foldedCase k), TE.decodeUtf8 v) | (k, v) <- requestHeaders req]
            key = case lookup "x-amz-target" headers of
              Just t -> t
              Nothing -> case [a | p <- T.splitOn "&" body, Just a <- [T.stripPrefix "Action=" p]] of
                (a : _) -> "sts:" <> a
                [] -> TE.decodeUtf8 (requestMethod req) <> " " <> TE.decodeUtf8 (rawPathInfo req)
        atomicModifyIORef' seen (\ss -> (ss <> [Seen key body headers], ()))
        let (status, answer) = fromMaybe (404, "{}") (lookup key script)
        respond (responseLBS (mkStatus status "") [] answer)
  testWithApplication (pure app) $ \port -> action ("http://127.0.0.1:" <> show port) seen

json :: A.Value -> BL.ByteString
json = A.encode

caller :: (Text, (Int, BL.ByteString))
caller = ("sts:GetCallerIdentity", (200, "<GetCallerIdentityResponse><GetCallerIdentityResult><Arn>arn:aws:iam::123456789012:user/ci</Arn></GetCallerIdentityResult></GetCallerIdentityResponse>"))

awsError :: Text -> Text -> BL.ByteString
awsError kind msg = json (A.object [("__type", A.String ("com.amazonaws.secretsmanager#" <> kind)), ("message", A.String msg)])

-- | An environment with keys, a region and the endpoint.
keysAt :: String -> [(String, String)]
keysAt addr =
  [ ("AWS_ACCESS_KEY_ID", "AKID"),
    ("AWS_SECRET_ACCESS_KEY", "secret"),
    ("AWS_REGION", "eu-west-1"),
    ("AWS_ENDPOINT_URL", addr),
    ("HOME", "/nonexistent")
  ]

sm, ssm :: [(String, String)] -> IO SecretProvider
sm env = awsSmProvider (Map.fromList env) >>= either (fail . show) pure
ssm env = awsSsmProvider (Map.fromList env) >>= either (fail . show) pure

refused :: [(String, String)] -> IO (Maybe SecretError)
refused env = either Just (const Nothing) <$> awsSmProvider (Map.fromList env)

locator :: SecretProvider -> Text -> Locator
locator p body = either (error . show) id (provParse p body)

loggedIn :: SecretProvider -> IO Session
loggedIn p = provLogin p >>= either (fail . show) pure

makeExecutable :: FilePath -> IO ()
makeExecutable f = getPermissions f >>= setPermissions f . setOwnerExecutable True

codeOf :: Either SecretError a -> Maybe ErrorCode
codeOf = either (Just . seCode) (const Nothing)

spec :: Spec
spec = do
  describe "references (spec 9.8)" $ do
    it "takes a secret id or a parameter name, one version selector and an optional field" $ do
      parseSmRef "arn:aws:secretsmanager:us-east-1:1:secret:db-AbCdEf?version-id=v1#user"
        `shouldBe` Right (AwsRef "arn:aws:secretsmanager:us-east-1:1:secret:db-AbCdEf" (Just ("version-id", "v1")) "user")
      parseSsmRef "/app/token?label=prod" `shouldBe` Right (AwsRef "/app/token" (Just ("label", "prod")) "")
    it "rejects what it cannot read unambiguously" $ do
      mapM_ (\b -> codeOf (parseSmRef b) `shouldBe` Just EIoSecretRef) ["", "#f", "db#", "db?version-stage=", "db?version-stage=A&version-id=b", "db?label=x"]
      mapM_ (\b -> codeOf (parseSsmRef b) `shouldBe` Just EIoSecretRef) ["/p?version=0", "/p?version=-1", "/p?version-stage=AWSCURRENT"]

  describe "the configuration (spec 9.8)" $ do
    it "needs a region" $
      refused [("AWS_ACCESS_KEY_ID", "a"), ("AWS_SECRET_ACCESS_KEY", "s"), ("HOME", "/nonexistent")]
        `shouldReturn` Just (SecretError EIoSecretProvider "aws-sm: no region: set AWS_REGION, or a region in the profile")
    it "refuses half a key pair, a web identity with no role and a profile that is not there" $ do
      let base = [("AWS_REGION", "eu-west-1"), ("HOME", "/nonexistent")]
      refused (("AWS_ACCESS_KEY_ID", "a") : base)
        `shouldReturn` Just (SecretError EIoSecretProvider "aws-sm: AWS_ACCESS_KEY_ID is set but AWS_SECRET_ACCESS_KEY is not")
      refused (("AWS_WEB_IDENTITY_TOKEN_FILE", "/t") : base)
        `shouldReturn` Just (SecretError EIoSecretProvider "aws-sm: AWS_WEB_IDENTITY_TOKEN_FILE is set but AWS_ROLE_ARN is not")
      refused (("AWS_PROFILE", "nope") : base)
        `shouldReturn` Just (SecretError EIoSecretProvider "aws-sm: no profile 'nope' in the shared config or credentials file")
    it "refuses a profile that signs in through the AWS CLI when there is no aws on PATH" $
      withSystemTempDirectory "aws-home" $ \home -> do
        writeFile (home </> "config") "[profile sso]\nsso_session = corp\nregion = eu-west-1\n"
        refused [("AWS_CONFIG_FILE", home </> "config"), ("AWS_PROFILE", "sso"), ("HOME", home), ("PATH", home)]
          `shouldReturn` Just (SecretError EIoSecretProvider "aws-sm: profile 'sso' signs in through the AWS CLI (aws configure export-credentials), and 'aws' is not on PATH")
    it "refuses no credentials at all when the instance metadata service is turned off" $
      fmap seCode <$> refused [("AWS_REGION", "eu-west-1"), ("AWS_EC2_METADATA_DISABLED", "true"), ("HOME", "/nonexistent")]
        `shouldReturn` Just EIoSecretProvider
    it "names the endpoint of the region, and the one the environment gives" $ do
      p <- sm [("AWS_ACCESS_KEY_ID", "a"), ("AWS_SECRET_ACCESS_KEY", "s"), ("AWS_REGION", "cn-north-1"), ("HOME", "/nonexistent")]
      provTarget p `shouldBe` "https://secretsmanager.cn-north-1.amazonaws.com.cn"
      q <- ssm [("AWS_ACCESS_KEY_ID", "a"), ("AWS_SECRET_ACCESS_KEY", "s"), ("AWS_DEFAULT_REGION", "us-east-2"), ("AWS_ENDPOINT_URL_SSM", "http://localhost:4566/"), ("HOME", "/nonexistent")]
      provTarget q `shouldBe` "http://localhost:4566"
      provScheme q `shouldBe` "aws-ssm"

  describe "the auth stage (spec 11.10)" $ do
    it "signs GetCallerIdentity with the keys of the environment, and names who they are" $
      withAws [caller] $ \addr seen -> do
        p <- sm (("AWS_SESSION_TOKEN", "tok") : keysAt addr)
        fmap sessSummary <$> provLogin p `shouldReturn` Right "environment, arn:aws:iam::123456789012:user/ci"
        [s] <- readIORef seen
        let auth = fromMaybe "" (lookup "authorization" (seenHeaders s))
        auth `shouldSatisfy` T.isPrefixOf "AWS4-HMAC-SHA256 Credential=AKID/"
        auth `shouldSatisfy` T.isInfixOf "/eu-west-1/sts/aws4_request"
        lookup "x-amz-security-token" (seenHeaders s) `shouldBe` Just "tok"
    it "reports credentials STS rejects as E-IO-SECRET-AUTH" $
      withAws [("sts:GetCallerIdentity", (403, "<ErrorResponse><Error><Code>ExpiredToken</Code><Message>The security token included in the request is expired</Message></Error></ErrorResponse>"))] $ \addr _ -> do
        p <- sm (keysAt addr)
        provLogin p `shouldReturnError` SecretError EIoSecretAuth "aws-sm: STS: ExpiredToken: The security token included in the request is expired"
    it "takes the keys of the profile from the shared credentials file, and the region from the config file" $
      withSystemTempDirectory "aws-home" $ \home -> withAws [caller] $ \addr _ -> do
        writeFile (home </> "credentials") "[dev]\naws_access_key_id = AKDEV\naws_secret_access_key = s\n"
        writeFile (home </> "config") "[profile dev]\nregion = ap-northeast-1\n"
        p <- sm [("AWS_SHARED_CREDENTIALS_FILE", home </> "credentials"), ("AWS_CONFIG_FILE", home </> "config"), ("AWS_PROFILE", "dev"), ("AWS_ENDPOINT_URL", addr), ("HOME", home)]
        fmap sessSummary <$> provLogin p `shouldReturn` Right "profile dev, arn:aws:iam::123456789012:user/ci"
    it "runs the profile's credential_process, and reports its failure" $
      withSystemTempDirectory "aws-home" $ \home -> withAws [caller] $ \addr seen -> do
        writeFile (home </> "config") "[default]\nregion = eu-west-1\ncredential_process = printf '{\"Version\":1,\"AccessKeyId\":\"AKPROC\",\"SecretAccessKey\":\"s\",\"SessionToken\":\"st\"}'\n[profile broken]\nregion = eu-west-1\ncredential_process = sh -c 'echo expired >&2; exit 1'\n"
        p <- sm [("AWS_CONFIG_FILE", home </> "config"), ("AWS_ENDPOINT_URL", addr), ("HOME", home)]
        fmap sessSummary <$> provLogin p `shouldReturn` Right "credential_process of profile 'default', arn:aws:iam::123456789012:user/ci"
        ss <- readIORef seen
        map (lookup "x-amz-security-token" . seenHeaders) ss `shouldBe` [Just "st"]
        broken <- sm [("AWS_CONFIG_FILE", home </> "config"), ("AWS_PROFILE", "broken"), ("AWS_ENDPOINT_URL", addr), ("HOME", home)]
        provLogin broken `shouldReturnError` SecretError EIoSecretAuth "aws-sm: credential_process of profile 'broken' failed: expired"
    it "asks the AWS CLI for the credentials of an SSO profile" $
      withSystemTempDirectory "aws-home" $ \home -> withAws [caller] $ \addr _ -> do
        writeFile (home </> "config") "[profile sso]\nsso_session = corp\nregion = eu-west-1\n"
        writeFile (home </> "aws") "#!/bin/sh\n[ \"$*\" = 'configure export-credentials --profile sso --format process' ] || exit 2\necho '{\"Version\":1,\"AccessKeyId\":\"AKSSO\",\"SecretAccessKey\":\"s\"}'\n"
        makeExecutable (home </> "aws")
        p <- sm [("AWS_CONFIG_FILE", home </> "config"), ("AWS_PROFILE", "sso"), ("AWS_ENDPOINT_URL", addr), ("HOME", home), ("PATH", home)]
        fmap sessSummary <$> provLogin p `shouldReturn` Right "profile 'sso' (aws configure export-credentials), arn:aws:iam::123456789012:user/ci"
    it "exchanges a web identity token for credentials, unsigned" $
      withSystemTempDirectory "aws-home" $ \home -> withAws [caller, ("sts:AssumeRoleWithWebIdentity", (200, "<R><Credentials><AccessKeyId>AKWEB</AccessKeyId><SecretAccessKey>s</SecretAccessKey><SessionToken>web+tok</SessionToken></Credentials></R>"))] $ \addr seen -> do
        writeFile (home </> "token") "jwt\n"
        p <- sm [("AWS_WEB_IDENTITY_TOKEN_FILE", home </> "token"), ("AWS_ROLE_ARN", "arn:aws:iam::1:role/ci"), ("AWS_REGION", "eu-west-1"), ("AWS_ENDPOINT_URL", addr), ("HOME", home)]
        fmap sessSummary <$> provLogin p `shouldReturn` Right "web identity, arn:aws:iam::1:role/ci, arn:aws:iam::123456789012:user/ci"
        [assume, identity] <- readIORef seen
        lookup "authorization" (seenHeaders assume) `shouldBe` Nothing
        seenBody assume `shouldSatisfy` T.isInfixOf "WebIdentityToken=jwt"
        lookup "x-amz-security-token" (seenHeaders identity) `shouldBe` Just "web+tok"
    it "takes credentials from the container endpoint, with its authorization token" $
      withAws [caller, ("GET /creds", (200, json (A.object [("AccessKeyId", "AKECS"), ("SecretAccessKey", "s"), ("Token", "t")])))] $ \addr seen -> do
        p <- sm [("AWS_CONTAINER_CREDENTIALS_FULL_URI", addr <> "/creds"), ("AWS_CONTAINER_AUTHORIZATION_TOKEN", "Bearer x"), ("AWS_REGION", "eu-west-1"), ("AWS_ENDPOINT_URL", addr), ("HOME", "/nonexistent")]
        fmap sessSummary <$> provLogin p `shouldReturn` Right "the container credentials endpoint, arn:aws:iam::123456789012:user/ci"
        (creds : _) <- readIORef seen
        lookup "authorization" (seenHeaders creds) `shouldBe` Just "Bearer x"
    it "takes credentials from the instance metadata service with a session token, and says when there is none" $ do
      let imds =
            [ ("PUT /latest/api/token", (200, "imds-token")),
              ("GET /latest/meta-data/iam/security-credentials/", (200, "web-role\n")),
              ("GET /latest/meta-data/iam/security-credentials/web-role", (200, json (A.object [("AccessKeyId", "AKEC2"), ("SecretAccessKey", "s"), ("Token", "t")])))
            ]
      withAws (caller : imds) $ \addr seen -> do
        p <- sm [("AWS_EC2_METADATA_SERVICE_ENDPOINT", addr), ("AWS_REGION", "eu-west-1"), ("AWS_ENDPOINT_URL", addr), ("HOME", "/nonexistent")]
        fmap sessSummary <$> provLogin p `shouldReturn` Right "the instance metadata service, arn:aws:iam::123456789012:user/ci"
        ss <- readIORef seen
        map (lookup "x-aws-ec2-metadata-token" . seenHeaders) (take 2 (drop 1 ss)) `shouldBe` [Just "imds-token", Just "imds-token"]
      p <- sm [("AWS_EC2_METADATA_SERVICE_ENDPOINT", "http://127.0.0.1:1"), ("AWS_REGION", "eu-west-1"), ("HOME", "/nonexistent")]
      provLogin p `shouldReturnError` SecretError EIoSecretAuth "aws-sm: no credentials: none in the environment or the shared files, and no instance metadata service answered"

  describe "reading a secret (spec 9.8)" $ do
    it "gives the whole value and, when it is a JSON object, each key" $
      withAws [caller, ("secretsmanager.GetSecretValue", (200, json (A.object [("SecretString", "{\"user\":\"app\",\"port\":5432,\"none\":null}")])))] $ \addr seen -> do
        p <- sm (keysAt addr)
        s <- loggedIn p
        r <- provRead p s (locator p "prod/db?version-stage=AWSPREVIOUS#user")
        fmap sdFields r `shouldBe` Right (Map.fromList [("", "{\"user\":\"app\",\"port\":5432,\"none\":null}"), ("user", "app"), ("port", "5432")])
        ss <- readIORef seen
        fmap (A.decode . BL.fromStrict . TE.encodeUtf8 . seenBody) (lookup' "secretsmanager.GetSecretValue" ss)
          `shouldBe` Just (Just (A.object [("SecretId", "prod/db"), ("VersionStage", "AWSPREVIOUS")]))
    it "gives a binary secret as its base64" $
      withAws [caller, ("secretsmanager.GetSecretValue", (200, json (A.object [("SecretBinary", "AAEC")])))] $ \addr _ -> do
        p <- sm (keysAt addr)
        s <- loggedIn p
        fmap sdFields <$> provRead p s (locator p "bin") `shouldReturn` Right (Map.fromList [("", "AAEC")])
    it "reads a secret named by ARN in the ARN's region" $
      withAws [caller, ("secretsmanager.GetSecretValue", (200, json (A.object [("SecretString", "v")])))] $ \addr seen -> do
        p <- sm (keysAt addr)
        s <- loggedIn p
        _ <- provRead p s (locator p "arn:aws:secretsmanager:ap-south-1:1:secret:db-AbCdEf")
        ss <- readIORef seen
        fmap (lookup "authorization" . seenHeaders) (lookup' "secretsmanager.GetSecretValue" ss)
          `shouldSatisfy` maybe False (maybe False (T.isInfixOf "/ap-south-1/secretsmanager/aws4_request"))
    it "names a missing secret, a refused one and a failing service, each its own way" $
      mapM_
        ( \(answer, expected) -> withAws [caller, ("secretsmanager.GetSecretValue", answer)] $ \addr _ -> do
            p <- sm (keysAt addr)
            s <- loggedIn p
            provRead p s (locator p "prod/db#user") `shouldReturnError` expected
        )
        [ ((400, awsError "ResourceNotFoundException" "Secrets Manager can't find the specified secret."), SecretError EIoSecretNotFound "aws-sm: 'prod/db': ResourceNotFoundException: Secrets Manager can't find the specified secret."),
          ((400, awsError "AccessDeniedException" "not authorized"), SecretError EIoSecretAuth "aws-sm: 'prod/db': AccessDeniedException: not authorized"),
          ((500, awsError "InternalServiceError" "boom"), SecretError EIoSecretUnreachable "aws-sm: unexpected response (status 500): InternalServiceError: boom")
        ]
    it "reads a parameter decrypted, at the version asked for" $
      withAws [caller, ("AmazonSSM.GetParameter", (200, json (A.object [("Parameter", A.object [("Value", "s3cret"), ("Type", "SecureString")])])))] $ \addr seen -> do
        p <- ssm (keysAt addr)
        s <- loggedIn p
        fmap sdFields <$> provRead p s (locator p "/app/token?version=3") `shouldReturn` Right (Map.fromList [("", "s3cret")])
        ss <- readIORef seen
        fmap (A.decode . BL.fromStrict . TE.encodeUtf8 . seenBody) (lookup' "AmazonSSM.GetParameter" ss)
          `shouldBe` Just (Just (A.object [("Name", "/app/token:3"), ("WithDecryption", A.Bool True)]))

  describe "probing a reference (spec 11.10)" $ do
    let described extra = ("secretsmanager.DescribeSecret", (200, json (A.object ([("VersionIdsToStages", A.object [("v1", A.toJSON ["AWSCURRENT" :: Text]), ("v0", A.toJSON ["AWSPREVIOUS" :: Text])])] <> extra))))
    it "finds the version stage or id in the description, which holds no value" $
      withAws [caller, described []] $ \addr seen -> do
        p <- sm (keysAt addr)
        s <- loggedIn p
        provProbe p s (locator p "prod/db#user") `shouldReturn` Right "found, version stage AWSCURRENT (read permission not checked)"
        provProbe p s (locator p "prod/db?version-id=v0") `shouldReturn` Right "found, version v0 (read permission not checked)"
        provProbe p s (locator p "prod/db?version-stage=OLD")
          `shouldReturnError` SecretError EIoSecretNotFound "aws-sm: 'prod/db?version-stage=OLD': no version has the stage 'OLD'"
        map seenAction <$> readIORef seen >>= (`shouldNotContain` ["secretsmanager.GetSecretValue"])
    it "reports a secret scheduled for deletion, and leaves existence unchecked without the describe permission" $ do
      withAws [caller, described [("DeletedDate", A.Number 1)]] $ \addr _ -> do
        p <- sm (keysAt addr)
        s <- loggedIn p
        codeOf <$> provProbe p s (locator p "prod/db") `shouldReturn` Just EIoSecretNotFound
      withAws [caller, ("secretsmanager.DescribeSecret", (400, awsError "AccessDeniedException" "no"))] $ \addr _ -> do
        p <- sm (keysAt addr)
        s <- loggedIn p
        provProbe p s (locator p "prod/db") `shouldReturn` Right "existence not checked: no permission to describe it"
    it "finds a parameter and its version in the parameter descriptions" $
      withAws [caller, ("AmazonSSM.DescribeParameters", (200, json (A.object [("Parameters", A.toJSON [A.object [("Name", "/app/token"), ("Type", "SecureString"), ("Version", A.Number 2)]])])))] $ \addr _ -> do
        p <- ssm (keysAt addr)
        s <- loggedIn p
        provProbe p s (locator p "/app/token") `shouldReturn` Right "found, SecureString, latest version 2 (read permission not checked)"
        provProbe p s (locator p "/app/token?version=3")
          `shouldReturnError` SecretError EIoSecretNotFound "aws-ssm: '/app/token?version=3': version 3 does not exist (latest 2)"

  describe "resolution (spec 9.8)" $
    it "answers two fields of one secret with one read" $
      withAws [caller, ("secretsmanager.GetSecretValue", (200, json (A.object [("SecretString", "{\"user\":\"app\",\"password\":\"pw\"}")])))] $ \addr seen -> do
        sr <-
          newSecretResolverWith . Map.fromList $
            [("LASK_SECRETS", "aws-sm"), ("U", "{aws-sm://prod/db#user}"), ("P", "{aws-sm://prod/db#password}"), ("W", "{aws-sm://prod/db}")] <> keysAt addr
        reg <- newSecretRegistry
        mapM (readEnvVar reg sr) ["U", "P", "W"] `shouldReturn` [Just "app", Just "pw", Just "{\"user\":\"app\",\"password\":\"pw\"}"]
        ss <- readIORef seen
        length (filter ((== "secretsmanager.GetSecretValue") . seenAction) ss) `shouldBe` 1
  where
    shouldReturnError act e = act >>= (`shouldBe` Left e) . either Left (const (Right ()))
    lookup' k ss = case filter ((== k) . seenAction) ss of
      (s : _) -> Just s
      [] -> Nothing
