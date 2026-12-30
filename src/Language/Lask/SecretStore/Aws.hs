{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The @aws-sm@ and @aws-ssm@ schemes (spec 9.8): AWS Secrets Manager
-- and AWS Systems Manager Parameter Store, spoken to over HTTP and
-- signed with Signature Version 4.
--
-- Configuration and credentials come from AWS's own variables and
-- files, in the order the AWS SDKs and CLI look for them, so that an
-- environment already set up for the AWS CLI works unchanged:
--
-- 1. @AWS_ACCESS_KEY_ID@, @AWS_SECRET_ACCESS_KEY@ and @AWS_SESSION_TOKEN@;
-- 2. @AWS_WEB_IDENTITY_TOKEN_FILE@ and @AWS_ROLE_ARN@;
-- 3. the profile (@AWS_PROFILE@, else @default@) of the shared files:
--    its keys, its @credential_process@, or, for a profile that signs
--    in some other way (SSO, an assumed role), what
--    @aws configure export-credentials@ makes of it;
-- 4. the container credentials endpoint (ECS, EKS Pod Identity);
-- 5. the instance metadata service (EC2).
module Language.Lask.SecretStore.Aws
  ( -- * References
    AwsRef (..),
    parseSmRef,
    parseSsmRef,

    -- * Providers
    awsSmProvider,
    awsSsmProvider,

    -- * Pieces, exposed for tests
    Credentials (..),
    signedHeaders,
    parseIni,
    xmlText,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (try)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified "base16-bytestring" Data.ByteString.Base16 as B16
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import Data.Char (isAsciiLower, isDigit, isSpace)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Scientific (toBoundedInteger)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified Data.Vector as V
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.SecretStore.Common
import Language.Lask.SecretStore.Types
import Network.HTTP.Client (HttpException, Manager, RequestBody (..), httpLbs, parseRequest, responseBody, responseStatus)
import qualified Network.HTTP.Client as H
import Network.HTTP.Types (urlEncode)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Timeout (timeout)

-- References ------------------------------------------------------------------

-- | A parsed reference: the secret or parameter, the one parameter
-- that selects its version, if any, and the field ('wholeValue' for
-- none).
data AwsRef = AwsRef
  { arId :: Text,
    arVersion :: Maybe (Text, Text),
    arField :: Text
  }
  deriving (Show, Eq)

-- | @aws-sm://\<secret-id\>[?version-stage=\<stage\>|?version-id=\<id\>][#\<field\>]@,
-- where the secret id is a name or an ARN.
--
-- >>> parseSmRef (T.pack "prod/db#password")
-- Right (AwsRef {arId = "prod/db", arVersion = Nothing, arField = "password"})
-- >>> parseSmRef (T.pack "prod/api-key?version-stage=AWSPREVIOUS")
-- Right (AwsRef {arId = "prod/api-key", arVersion = Just ("version-stage","AWSPREVIOUS"), arField = ""})
-- >>> either (Just . seMessage) (const Nothing) (parseSmRef (T.pack "db?version=2"))
-- Just "malformed aws-sm reference 'db?version=2': the parameters a reference takes are version-stage and version-id, one of them"
parseSmRef :: Text -> Either SecretError AwsRef
parseSmRef = parseAwsRef "aws-sm" ["version-stage", "version-id"]

-- | @aws-ssm://\<name\>[?version=\<n\>|?label=\<label\>][#\<field\>]@.
--
-- >>> parseSsmRef (T.pack "/prod/db/password?version=3")
-- Right (AwsRef {arId = "/prod/db/password", arVersion = Just ("version","3"), arField = ""})
-- >>> either (Just . seMessage) (const Nothing) (parseSsmRef (T.pack "/p?version=x"))
-- Just "malformed aws-ssm reference '/p?version=x': version must be a positive integer"
parseSsmRef :: Text -> Either SecretError AwsRef
parseSsmRef body = do
  r <- parseAwsRef "aws-ssm" ["version", "label"] body
  case arVersion r of
    Just ("version", v) | T.null v || not (T.all isDigit v) || T.all (== '0') v ->
      Left (SecretError EIoSecretRef ("malformed aws-ssm reference '" <> body <> "': version must be a positive integer"))
    _ -> Right r

parseAwsRef :: Text -> [Text] -> Text -> Either SecretError AwsRef
parseAwsRef scheme params body = do
  let (idQuery, fieldPart) = T.breakOn "#" body
      (ident, query) = T.breakOn "?" idQuery
  field <- case T.stripPrefix "#" fieldPart of
    Nothing -> Right wholeValue
    Just f | T.null f -> bad "the field after '#' is empty"
    Just f -> Right f
  if T.null ident then bad "the name is empty" else Right ()
  version <- case T.stripPrefix "?" query of
    Nothing -> Right Nothing
    Just q -> case T.breakOn "=" q of
      (k, v)
        | k `elem` params,
          Just val <- T.stripPrefix "=" v,
          not (T.null val),
          not (T.any (== '&') val) ->
            Right (Just (k, val))
      _ -> bad ("the parameters a reference takes are " <> T.intercalate " and " params <> ", one of them")
  Right (AwsRef ident version field)
  where
    bad why = Left (SecretError EIoSecretRef ("malformed " <> scheme <> " reference '" <> body <> "': " <> why))

-- | The identity of one read: the reference without its field.
locateWith :: (Text -> Either SecretError AwsRef) -> Text -> Either SecretError Locator
locateWith parse body = do
  r <- parse body
  Right (Locator (refKey r) (arField r) body)

refKey :: AwsRef -> Text
refKey r = arId r <> maybe "" (\(k, v) -> "?" <> k <> "=" <> v) (arVersion r)

-- Signature Version 4 -----------------------------------------------------------

data Credentials = Credentials
  { credKeyId :: Text,
    credSecret :: Text,
    credToken :: Maybe Text
  }

-- | The headers that sign a request, beyond those given: @x-amz-date@,
-- @x-amz-security-token@ when the credentials have a session token,
-- and @authorization@. The host is signed and not returned, since the
-- HTTP client sends it.
--
-- The example is AWS's own test case @get-vanilla@:
--
-- >>> import Data.Time (UTCTime (..), fromGregorian)
-- >>> let t = UTCTime (fromGregorian 2015 8 30) (12 * 3600 + 36 * 60)
-- >>> let c = Credentials (T.pack "AKIDEXAMPLE") (T.pack "wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY") Nothing
-- >>> lookup (BC.pack "authorization") (signedHeaders c (T.pack "us-east-1") (T.pack "service") t (BC.pack "GET") (BC.pack "example.amazonaws.com") (BC.pack "/") (BC.pack "") [] (BC.pack ""))
-- Just "AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/20150830/us-east-1/service/aws4_request, SignedHeaders=host;x-amz-date, Signature=5fa00fa31553b73ebf1942676e86291e8372ff2a2260956d9b8aae1d763fbf31"
signedHeaders ::
  Credentials ->
  -- | region
  Text ->
  -- | service
  Text ->
  UTCTime ->
  -- | method
  ByteString ->
  -- | host
  ByteString ->
  -- | path
  ByteString ->
  -- | canonical query
  ByteString ->
  -- | headers to sign and send, names in lower case
  [(ByteString, ByteString)] ->
  -- | payload
  ByteString ->
  [(ByteString, ByteString)]
signedHeaders cred region service now verb host path query headers payload =
  added <> [("authorization", authorization)]
  where
    amzDate = BC.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now)
    day = BC.pack (formatTime defaultTimeLocale "%Y%m%d" now)
    added = [("x-amz-date", amzDate)] <> [("x-amz-security-token", TE.encodeUtf8 t) | Just t <- [credToken cred]]
    toSign = sortOn fst ([("host", host)] <> headers <> added)
    names = BC.intercalate ";" (map fst toSign)
    canonical =
      BC.intercalate
        "\n"
        [ verb,
          path,
          query,
          BC.concat [k <> ":" <> BC.strip v <> "\n" | (k, v) <- toSign],
          names,
          hexHash payload
        ]
    scope = BC.intercalate "/" [day, enc region, enc service, "aws4_request"]
    stringToSign = BC.intercalate "\n" ["AWS4-HMAC-SHA256", amzDate, scope, hexHash canonical]
    key =
      foldl
        SHA256.hmac
        ("AWS4" <> enc (credSecret cred))
        [day, enc region, enc service, "aws4_request"]
    signature = B16.encode (SHA256.hmac key stringToSign)
    authorization =
      "AWS4-HMAC-SHA256 Credential="
        <> enc (credKeyId cred)
        <> "/"
        <> scope
        <> ", SignedHeaders="
        <> names
        <> ", Signature="
        <> signature
    enc = TE.encodeUtf8
    hexHash = B16.encode . SHA256.hash

-- Configuration ------------------------------------------------------------------

-- | One of the two services, as the provider speaks to it.
data Service = Service
  { svcScheme :: Text,
    -- | The name requests are signed for, and the host prefix.
    svcName :: Text,
    -- | What @AWS_ENDPOINT_URL_\<…\>@ names it.
    svcEndpointVar :: String,
    svcTargetPrefix :: Text
  }

secretsManager, parameterStore :: Service
secretsManager = Service "aws-sm" "secretsmanager" "AWS_ENDPOINT_URL_SECRETS_MANAGER" "secretsmanager"
parameterStore = Service "aws-ssm" "ssm" "AWS_ENDPOINT_URL_SSM" "AmazonSSM"

stsService :: Service
stsService = Service "sts" "sts" "AWS_ENDPOINT_URL_STS" ""

-- | Where the credentials will come from, decided from variables and
-- files alone; obtaining them is the login.
data Source
  = Static Text Credentials
  | WebIdentity FilePath Text Text
  | Process Text Text
  | ExportFrom FilePath Text
  | Container Text (Maybe Text)
  | InstanceMetadata Text

data Config = Config
  { cfgService :: Service,
    cfgEnv :: Map String String,
    cfgRegion :: Text,
    cfgSource :: Source,
    cfgManager :: Manager
  }

awsSmProvider :: Map String String -> IO (Either SecretError SecretProvider)
awsSmProvider = providerFor secretsManager

awsSsmProvider :: Map String String -> IO (Either SecretError SecretProvider)
awsSsmProvider = providerFor parameterStore

-- | The provider, configured from the environment and the shared
-- files. A configuration problem is 'EIoSecretProvider' and is
-- reported before any request.
providerFor :: Service -> Map String String -> IO (Either SecretError SecretProvider)
providerFor svc env = do
  configIni <- readIni (fromMaybe (home </> ".aws" </> "config") (str "AWS_CONFIG_FILE"))
  credsIni <- readIni (fromMaybe (home </> ".aws" </> "credentials") (str "AWS_SHARED_CREDENTIALS_FILE"))
  let profileName = fromMaybe "default" (var "AWS_PROFILE" <|> var "AWS_DEFAULT_PROFILE")
      profileExplicit = isJust (var "AWS_PROFILE" <|> var "AWS_DEFAULT_PROFILE")
      configSection = Map.lookup (if profileName == "default" then "default" else "profile " <> profileName) configIni
      credsSection = Map.lookup profileName credsIni
      profile = Map.union (fromMaybe Map.empty credsSection) (fromMaybe Map.empty configSection)
      region = var "AWS_REGION" <|> var "AWS_DEFAULT_REGION" <|> Map.lookup "region" profile
  awsCli <- findTool env "aws"
  let source
        | Just k <- var "AWS_ACCESS_KEY_ID" = case var "AWS_SECRET_ACCESS_KEY" of
            Just s -> Right (Static "environment" (Credentials k s (var "AWS_SESSION_TOKEN")))
            Nothing -> Left "AWS_ACCESS_KEY_ID is set but AWS_SECRET_ACCESS_KEY is not"
        | Just _ <- var "AWS_SECRET_ACCESS_KEY" = Left "AWS_SECRET_ACCESS_KEY is set but AWS_ACCESS_KEY_ID is not"
        | Just f <- str "AWS_WEB_IDENTITY_TOKEN_FILE" = case var "AWS_ROLE_ARN" of
            Just role -> Right (WebIdentity f role (fromMaybe "lask" (var "AWS_ROLE_SESSION_NAME")))
            Nothing -> Left "AWS_WEB_IDENTITY_TOKEN_FILE is set but AWS_ROLE_ARN is not"
        | isJust configSection || isJust credsSection = fromProfile profileName profile awsCli
        | profileExplicit = Left ("no profile '" <> profileName <> "' in the shared config or credentials file")
        | Just uri <- var "AWS_CONTAINER_CREDENTIALS_RELATIVE_URI" = Right (Container ("http://169.254.170.2" <> uri) Nothing)
        | Just url <- var "AWS_CONTAINER_CREDENTIALS_FULL_URI" = Right (Container url Nothing)
        | var "AWS_EC2_METADATA_DISABLED" == Just "true" =
            Left "no credentials: set AWS_ACCESS_KEY_ID and AWS_SECRET_ACCESS_KEY, or AWS_PROFILE"
        | otherwise =
            Right (InstanceMetadata (T.dropWhileEnd (== '/') (fromMaybe "http://169.254.169.254" (var "AWS_EC2_METADATA_SERVICE_ENDPOINT"))))
  case (region, source) of
    (Nothing, _) -> pure (configError "no region: set AWS_REGION, or a region in the profile")
    (_, Left why) -> pure (configError why)
    (Just r, Right s) -> do
      s' <- containerToken s
      mgr <- boundedManager 10
      pure (Right (provider (Config svc env r s' mgr)))
  where
    var = nonEmptyVar env
    str k = T.unpack <$> var k
    home = maybe "/nonexistent" T.unpack (var "HOME")
    configError why = Left (SecretError EIoSecretProvider (svcScheme svc <> ": " <> why))
    readIni path = do
      exists <- doesFileExist path
      if exists then parseIni . T.pack <$> readFile path else pure Map.empty
    -- The token the container endpoint wants, from the variable or the
    -- file it names.
    containerToken s = case s of
      Container url _
        | Just t <- var "AWS_CONTAINER_AUTHORIZATION_TOKEN" -> pure (Container url (Just t))
        | Just f <- str "AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE" -> do
            exists <- doesFileExist f
            t <- if exists then Just . T.strip . T.pack <$> readFile f else pure Nothing
            pure (Container url t)
      _ -> pure s

-- | Where a profile's credentials come from.
fromProfile :: Text -> Map Text Text -> Maybe FilePath -> Either Text Source
fromProfile name profile awsCli
  | Just k <- key "aws_access_key_id",
    Just s <- key "aws_secret_access_key" =
      Right (Static ("profile " <> name) (Credentials k s (key "aws_session_token")))
  | Just cmd <- key "credential_process" = Right (Process name cmd)
  | any (isJust . key) ["sso_session", "sso_start_url", "role_arn", "web_identity_token_file", "source_profile", "login_session"] =
      case awsCli of
        Just exe -> Right (ExportFrom exe name)
        Nothing ->
          Left ("profile '" <> name <> "' signs in through the AWS CLI (aws configure export-credentials), and 'aws' is not on PATH")
  | otherwise = Left ("profile '" <> name <> "' has no credentials")
  where
    key k = case Map.lookup k profile of
      Just v | not (T.null v) -> Just v
      _ -> Nothing

-- | The sections of an INI file as the AWS shared files write them:
-- @[name]@, then @key = value@ lines. Comments and the indented lines
-- of a nested setting are skipped.
--
-- >>> parseIni (T.pack "[default]\nregion = eu-west-1\n# c\n[profile ci]\ns3 =\n  max = 1\naws_access_key_id=AK\n")
-- fromList [("default",fromList [("region","eu-west-1")]),("profile ci",fromList [("aws_access_key_id","AK"),("s3","")])]
parseIni :: Text -> Map Text (Map Text Text)
parseIni = go Nothing Map.empty . T.lines
  where
    go _ acc [] = acc
    go section acc (l : ls)
      | T.null stripped || T.head stripped `elem` ['#', ';'] = go section acc ls
      | isSpace (T.head l) = go section acc ls
      | Just inner <- T.stripPrefix "[" stripped >>= T.stripSuffix "]" =
          let name = T.unwords (T.words inner)
           in go (Just name) (Map.insertWith (\_ old -> old) name Map.empty acc) ls
      | Just s <- section,
        (k, v) <- T.breakOn "=" stripped,
        not (T.null v) =
          go section (Map.adjust (Map.insert (T.strip k) (T.strip (T.drop 1 v))) s acc) ls
      | otherwise = go section acc ls
      where
        stripped = T.strip l

-- Requests -------------------------------------------------------------------------

-- | The endpoint of a service in a region, unless the environment names
-- one, as the AWS SDKs take @AWS_ENDPOINT_URL_\<SERVICE\>@ and
-- @AWS_ENDPOINT_URL@.
endpoint :: Map String String -> Service -> Text -> Text
endpoint env svc region =
  maybe standard (T.dropWhileEnd (== '/')) (nonEmptyVar env (svcEndpointVar svc) <|> nonEmptyVar env "AWS_ENDPOINT_URL")
  where
    standard = "https://" <> svcName svc <> "." <> region <> ".amazonaws.com" <> (if "cn-" `T.isPrefixOf` region then ".cn" else "")

data Reply = Reply
  { replyStatus :: Int,
    replyBody :: BL.ByteString
  }

-- | One request to an endpoint: signed when credentials are given. A
-- failure to get any response is 'EIoSecretUnreachable', described
-- from the failure alone, since the request carries credentials.
send ::
  Config ->
  Service ->
  Text ->
  Maybe Credentials ->
  [(ByteString, ByteString)] ->
  ByteString ->
  IO (Either SecretError Reply)
send cfg svc region cred headers payload = do
  let url = endpoint (cfgEnv cfg) svc region
  r <- try $ do
    req0 <- parseRequest (T.unpack url)
    now <- getCurrentTime
    let hostHeader =
          H.host req0
            <> if (H.secure req0 && H.port req0 == 443) || (not (H.secure req0) && H.port req0 == 80)
              then ""
              else BC.pack (':' : show (H.port req0))
        path = if BC.null (H.path req0) then "/" else H.path req0
        signing = case cred of
          Just c -> signedHeaders c region (svcName svc) now "POST" hostHeader path "" headers payload
          Nothing -> []
        req =
          req0
            { H.method = "POST",
              H.requestHeaders = [(CI.mk k, v) | (k, v) <- headers <> signing],
              H.requestBody = RequestBodyBS payload,
              H.redactHeaders = Set.fromList ["Authorization", "X-Amz-Security-Token"],
              H.redirectCount = 0
            }
    httpLbs req (cfgManager cfg)
  pure $ case r of
    Left e -> Left (SecretError EIoSecretUnreachable (svcScheme (cfgService cfg) <> ": " <> url <> ": " <> describeHttpError 10 e))
    Right resp -> Right (Reply (fromEnum (responseStatus resp)) (responseBody resp))

-- | A call of the JSON protocol both services speak.
callJson :: Config -> Credentials -> Text -> Text -> A.Value -> IO (Either SecretError (Either AwsError A.Value))
callJson cfg cred region action body = do
  let svc = cfgService cfg
      headers =
        [ ("content-type", "application/x-amz-json-1.1"),
          ("x-amz-target", TE.encodeUtf8 (svcTargetPrefix svc <> "." <> action))
        ]
  r <- send cfg svc region (Just cred) headers (BL.toStrict (A.encode body))
  pure $ do
    reply <- r
    let decoded = A.decode (replyBody reply)
    Right $
      if replyStatus reply == 200
        then maybe (Left (AwsError 200 "UnexpectedResponse" "the response is not JSON")) Right decoded
        else Left (jsonError (replyStatus reply) decoded)

-- | A failure the service reported: status, error type and message.
data AwsError = AwsError Int Text Text

jsonError :: Int -> Maybe A.Value -> AwsError
jsonError status body = AwsError status kind message
  where
    kind = maybe "" (T.takeWhileEnd (/= '#')) (body >>= textAt ["__type"])
    message = fromMaybe "" (body >>= \b -> textAt ["message"] b <|> textAt ["Message"] b)

-- | The code for a failure the service reported.
classify :: Text -> Text -> AwsError -> SecretError
classify scheme what (AwsError status kind message)
  | kind `elem` notFoundKinds = SecretError EIoSecretNotFound (prefix <> detail)
  | kind `elem` authKinds || status == 403 = SecretError EIoSecretAuth (prefix <> detail)
  | otherwise = SecretError EIoSecretUnreachable (scheme <> ": unexpected response (status " <> T.pack (show status) <> ")" <> detail)
  where
    prefix = scheme <> ": " <> what
    detail = (if T.null kind then "" else ": " <> kind) <> (if T.null message then "" else ": " <> message)
    notFoundKinds =
      [ "ResourceNotFoundException",
        "ParameterNotFound",
        "ParameterVersionNotFound",
        "ParameterVersionLabelNotFound",
        "InvalidRequestException",
        "ValidationException",
        "InvalidKeyId"
      ]
    authKinds =
      [ "AccessDeniedException",
        "AccessDenied",
        "UnrecognizedClientException",
        "InvalidClientTokenId",
        "InvalidSignatureException",
        "SignatureDoesNotMatch",
        "IncompleteSignature",
        "MissingAuthenticationToken",
        "ExpiredTokenException",
        "ExpiredToken",
        "DecryptionFailure",
        "KMSAccessDeniedException",
        "KMSInvalidStateException"
      ]

-- STS --------------------------------------------------------------------------------

-- | A call of the query protocol STS speaks; it answers in XML.
callSts :: Config -> Maybe Credentials -> [(ByteString, ByteString)] -> IO (Either SecretError (Int, Text))
callSts cfg cred params = do
  let form = BC.intercalate "&" [k <> "=" <> urlEncode True v | (k, v) <- params <> [("Version", "2011-06-15")]]
      headers = [("content-type", "application/x-www-form-urlencoded; charset=utf-8")]
  r <- send cfg stsService (cfgRegion cfg) cred headers form
  pure ((\reply -> (replyStatus reply, TE.decodeUtf8Lenient (BL.toStrict (replyBody reply)))) <$> r)

-- | The text of the first element with the tag, with the entities XML
-- escapes undone.
--
-- >>> xmlText (T.pack "Arn") (T.pack "<R><Arn>arn:aws:iam::1:user/a&amp;b</Arn></R>")
-- Just "arn:aws:iam::1:user/a&b"
xmlText :: Text -> Text -> Maybe Text
xmlText tag doc = do
  let (_, after) = T.breakOn ("<" <> tag <> ">") doc
  rest <- T.stripPrefix ("<" <> tag <> ">") after
  let (inner, close) = T.breakOn ("</" <> tag <> ">") rest
  if T.null close then Nothing else Just (unescape inner)
  where
    unescape =
      T.replace "&amp;" "&"
        . T.replace "&lt;" "<"
        . T.replace "&gt;" ">"
        . T.replace "&quot;" "\""
        . T.replace "&apos;" "'"

stsError :: Text -> Int -> Text -> SecretError
stsError scheme status doc =
  classify scheme "STS" (AwsError status (fromMaybe "" (xmlText "Code" doc)) (fromMaybe "" (xmlText "Message" doc)))

-- Credentials --------------------------------------------------------------------------

-- | The credentials, obtained from their source, and where from.
obtain :: Config -> IO (Either SecretError (Credentials, Text))
obtain cfg = case cfgSource cfg of
  Static how c -> pure (Right (c, how))
  Process name cmd -> do
    r <- runTool (cfgEnv cfg) 60 "/bin/sh" ["-c", T.unpack cmd]
    pure (fromProcess ("credential_process of profile '" <> name <> "'") r)
  ExportFrom exe name -> do
    r <- runTool (cfgEnv cfg) 60 exe ["configure", "export-credentials", "--profile", T.unpack name, "--format", "process"]
    pure (fromProcess ("profile '" <> name <> "' (aws configure export-credentials)") r)
  WebIdentity file role sessionName -> do
    exists <- doesFileExist file
    if not exists
      then pure (Left (authError ("AWS_WEB_IDENTITY_TOKEN_FILE: no file '" <> T.pack file <> "'")))
      else do
        token <- T.strip . T.pack <$> readFile file
        r <-
          callSts
            cfg
            Nothing
            [ ("Action", "AssumeRoleWithWebIdentity"),
              ("RoleArn", TE.encodeUtf8 role),
              ("RoleSessionName", TE.encodeUtf8 sessionName),
              ("WebIdentityToken", TE.encodeUtf8 token)
            ]
        pure $ do
          (status, doc) <- r
          case (status, xmlText "AccessKeyId" doc, xmlText "SecretAccessKey" doc) of
            (200, Just k, Just s) -> Right (Credentials k s (xmlText "SessionToken" doc), "web identity, " <> role)
            _ -> Left (stsError scheme status doc)
  Container url token -> do
    r <- getJson url [("Authorization", TE.encodeUtf8 t) | Just t <- [token]]
    pure (r >>= fromJson "the container credentials endpoint")
  InstanceMetadata base -> do
    tokenR <- request "PUT" (base <> "/latest/api/token") [("X-aws-ec2-metadata-token-ttl-seconds", "300")]
    case tokenR of
      Left _ -> pure (Left noCredentials)
      Right (_, imdsToken) -> do
        let auth = [("X-aws-ec2-metadata-token", TE.encodeUtf8 imdsToken)]
            rolesUrl = base <> "/latest/meta-data/iam/security-credentials/"
        roleR <- request "GET" rolesUrl auth
        case roleR of
          Right (200, roles) | (role : _) <- filter (not . T.null) (T.lines roles) -> do
            r <- getJson (rolesUrl <> T.strip role) auth
            pure (r >>= fromJson "the instance metadata service")
          _ -> pure (Left (authError "the instance metadata service has no role for this instance"))
  where
    scheme = svcScheme (cfgService cfg)
    authError why = SecretError EIoSecretAuth (scheme <> ": " <> why)
    noCredentials =
      authError "no credentials: none in the environment or the shared files, and no instance metadata service answered"
    fromProcess what r = case r of
      Left why -> Left (authError (what <> ": " <> why))
      Right res -> case toolExit res of
        ExitSuccess -> fromJson what (A.decode (BL.fromStrict (TE.encodeUtf8 (toolOut res))))
        ExitFailure _ -> Left (authError (what <> " failed: " <> firstLine (toolErr res)))
    fromJson what v = case v of
      Just o
        | Just k <- textAt ["AccessKeyId"] o,
          Just s <- textAt ["SecretAccessKey"] o ->
            Right (Credentials k s (textAt ["SessionToken"] o <|> textAt ["Token"] o), what)
      _ -> Left (authError (what <> ": no credentials in its answer"))
    -- The metadata services are local: they answer at once or not at
    -- all, and off AWS there is none to answer.
    request verb url headers = do
      r <- timeout 2000000 . try $ do
        req0 <- parseRequest (T.unpack url)
        let req = req0 {H.method = verb, H.requestHeaders = [(CI.mk k, v) | (k, v) <- headers], H.redirectCount = 0}
        resp <- httpLbs req (cfgManager cfg)
        pure (fromEnum (responseStatus resp), TE.decodeUtf8Lenient (BL.toStrict (responseBody resp)))
      pure $ case r of
        Nothing -> Left ()
        Just (Left (_ :: HttpException)) -> Left ()
        Just (Right v) -> Right v
    getJson url headers = do
      r <- request "GET" url headers
      pure $ case r of
        Right (200, body) -> Right (A.decode (BL.fromStrict (TE.encodeUtf8 body)))
        Right (s, _) -> Left (authError (url <> " answered with status " <> T.pack (show s)))
        Left () -> Left (SecretError EIoSecretUnreachable (scheme <> ": " <> url <> " did not answer"))

-- | Credentials travel in the session's token, which only this module
-- reads.
encodeSession :: Credentials -> Text
encodeSession c = T.intercalate "\n" [credKeyId c, credSecret c, fromMaybe "" (credToken c)]

decodeSession :: Session -> Credentials
decodeSession s = case T.splitOn "\n" (sessToken s) of
  [k, secret, t] -> Credentials k secret (if T.null t then Nothing else Just t)
  _ -> Credentials "" "" Nothing

-- Stages ----------------------------------------------------------------------------------

provider :: Config -> SecretProvider
provider cfg =
  SecretProvider
    { provScheme = svcScheme svc,
      provTarget = endpoint (cfgEnv cfg) svc (cfgRegion cfg),
      provParse = locateWith parse,
      provHealth = Nothing,
      provLogin = login cfg,
      provProbe = \session loc -> withRef loc (probe cfg (decodeSession session)),
      provRead = \session loc -> withRef loc (readSecret cfg (decodeSession session)),
      provRelease = \_ _ -> pure ()
    }
  where
    svc = cfgService cfg
    parse = if svcName svc == "ssm" then parseSsmRef else parseSmRef
    withRef loc k = either (pure . Left) k (parse (locBody loc))

-- | The credentials, and who they are: STS @GetCallerIdentity@, which
-- any credentials may call.
login :: Config -> IO (Either SecretError Session)
login cfg = do
  credE <- obtain cfg
  case credE of
    Left e -> pure (Left e)
    Right (cred, how) -> do
      r <- callSts cfg (Just cred) [("Action", "GetCallerIdentity")]
      pure $ do
        (status, doc) <- r
        case (status, xmlText "Arn" doc) of
          (200, Just arn) -> Right (Session (encodeSession cred) (how <> ", " <> arn))
          _ -> Left (stsError (svcScheme (cfgService cfg)) status doc)

-- | The region a reference is read in: an ARN's own, else the
-- configured one.
regionOf :: Config -> AwsRef -> Text
regionOf cfg ref = case T.splitOn ":" (arId ref) of
  ("arn" : _ : _ : r : _) | not (T.null r), T.all (\c -> isAsciiLower c || isDigit c || c == '-') r -> r
  _ -> cfgRegion cfg

readSecret :: Config -> Credentials -> AwsRef -> IO (Either SecretError SecretData)
readSecret cfg cred ref
  | svcName (cfgService cfg) == "ssm" = do
      let name = arId ref <> maybe "" (\(_, v) -> ":" <> v) (arVersion ref)
      r <- callJson cfg cred (regionOf cfg ref) "GetParameter" (A.object [("Name", A.String name), ("WithDecryption", A.Bool True)])
      pure $ case r of
        Left e -> Left e
        Right (Left err) -> Left (classify scheme (quoted ref) err)
        Right (Right v) -> case textAt ["Parameter", "Value"] v of
          Just value -> Right (fieldsOf value)
          Nothing -> Left (unexpectedShape ref)
  | otherwise = do
      let selector = case arVersion ref of
            Just ("version-stage", s) -> [("VersionStage", A.String s)]
            Just ("version-id", s) -> [("VersionId", A.String s)]
            _ -> []
      r <- callJson cfg cred (regionOf cfg ref) "GetSecretValue" (A.object (("SecretId", A.String (arId ref)) : selector))
      pure $ case r of
        Left e -> Left e
        Right (Left err) -> Left (classify scheme (quoted ref) err)
        Right (Right v) -> case (textAt ["SecretString"] v, textAt ["SecretBinary"] v) of
          (Just s, _) -> Right (fieldsOf s)
          -- A binary secret is given as the API gives it: base64.
          (_, Just b) -> Right (SecretData (Map.singleton wholeValue b) Nothing)
          _ -> Left (unexpectedShape ref)
  where
    scheme = svcScheme (cfgService cfg)
    unexpectedShape r = SecretError EIoSecretUnreachable (scheme <> ": " <> quoted r <> ": the response has no value")

-- | The value, and when it is a JSON object, each of its keys.
fieldsOf :: Text -> SecretData
fieldsOf value = SecretData (Map.insert wholeValue value keys) Nothing
  where
    keys = case A.decode (BL.fromStrict (TE.encodeUtf8 value)) of
      Just (A.Object o) -> Map.fromList [(AK.toText k, fieldText v) | (k, v) <- KM.toList o, v /= A.Null]
      _ -> Map.empty
    fieldText v = case v of
      A.String t -> t
      other -> TE.decodeUtf8 (BL.toStrict (A.encode other))

-- | Whether a reference can be read, without reading it: the secret's
-- or the parameter's description, which holds no value. Reading is
-- granted separately from describing, so the read permission is not
-- established; without the describe permission, existence is not
-- either.
probe :: Config -> Credentials -> AwsRef -> IO (Either SecretError Text)
probe cfg cred ref
  | svcName (cfgService cfg) == "ssm" = do
      let filters = A.object [("Key", "Name"), ("Option", "Equals"), ("Values", A.toJSON [arId ref])]
      r <- callJson cfg cred (regionOf cfg ref) "DescribeParameters" (A.object [("ParameterFilters", A.toJSON [filters])])
      pure $ case r of
        Left e -> Left e
        Right (Left err) -> described err
        Right (Right v) -> case arrayAt ["Parameters"] v of
          (p : _) -> do
            let latest = intAt ["Version"] p
                kind = fromMaybe "?" (textAt ["Type"] p)
            case (arVersion ref, latest) of
              (Just ("version", n), Just l)
                | read (T.unpack n) > l ->
                    Left (notFound ("version " <> n <> " does not exist (latest " <> T.pack (show l) <> ")"))
              _ -> Right ("found, " <> kind <> maybe "" (\l -> ", latest version " <> T.pack (show l)) latest <> unchecked)
          [] -> Left (notFound "no such parameter")
  | otherwise = do
      r <- callJson cfg cred (regionOf cfg ref) "DescribeSecret" (A.object [("SecretId", A.String (arId ref))])
      pure $ case r of
        Left e -> Left e
        Right (Left err) -> described err
        Right (Right v)
          | isJust (at ["DeletedDate"] v) -> Left (notFound "the secret is scheduled for deletion")
          | otherwise -> do
              let versions = case at ["VersionIdsToStages"] v of
                    Just (A.Object o) -> [(AK.toText k, [s | A.String s <- maybe [] V.toList (arrayOf x)]) | (k, x) <- KM.toList o]
                    _ -> []
              case fromMaybe ("version-stage", "AWSCURRENT") (arVersion ref) of
                ("version-id", vid)
                  | vid `notElem` map fst versions -> Left (notFound ("no version '" <> vid <> "'"))
                  | otherwise -> Right ("found, version " <> vid <> unchecked)
                (_, stage)
                  | stage `notElem` concatMap snd versions -> Left (notFound ("no version has the stage '" <> stage <> "'"))
                  | otherwise -> Right ("found, version stage " <> stage <> unchecked)
  where
    scheme = svcScheme (cfgService cfg)
    unchecked = " (read permission not checked)"
    notFound why = SecretError EIoSecretNotFound (scheme <> ": " <> quoted ref <> ": " <> why)
    described err@(AwsError status kind _)
      | status == 403 || kind `elem` ["AccessDeniedException", "AccessDenied"] =
          Right "existence not checked: no permission to describe it"
      | otherwise = Left (classify scheme (quoted ref) err)
    arrayOf x = case x of
      A.Array xs -> Just xs
      _ -> Nothing

quoted :: AwsRef -> Text
quoted ref = "'" <> refKey ref <> "'"

-- JSON ----------------------------------------------------------------------------------

at :: [Text] -> A.Value -> Maybe A.Value
at [] v = Just v
at (k : ks) (A.Object o) = KM.lookup (AK.fromText k) o >>= at ks
at _ _ = Nothing

textAt :: [Text] -> A.Value -> Maybe Text
textAt ks v = case at ks v of
  Just (A.String t) -> Just t
  _ -> Nothing

intAt :: [Text] -> A.Value -> Maybe Int
intAt ks v = case at ks v of
  Just (A.Number n) -> toBoundedInteger n
  _ -> Nothing

arrayAt :: [Text] -> A.Value -> [A.Value]
arrayAt ks v = case at ks v of
  Just (A.Array xs) -> V.toList xs
  _ -> []
