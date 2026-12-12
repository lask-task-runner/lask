{-# LANGUAGE OverloadedStrings #-}

module Language.Lask.Runtime.SecretsSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Language.Lask.ErrorCode (ErrorCode (ERuntimeCommandNonzero))
import Language.Lask.Runtime.Secrets
import Language.Lask.Runtime.Value
import qualified Data.Text as T
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

spec :: Spec
spec = do
  -- Each example has a registry of its own, as each run does.
  before newSecretRegistry $ do
    describe "secret masking (spec 12.8)" $ do
      it "leaves text alone when nothing is registered" $ \reg ->
        maskSecrets reg "terraform apply -var aws_secret_access_key=abcd1234"
          `shouldReturn` "terraform apply -var aws_secret_access_key=abcd1234"

      it "masks every occurrence of a registered value" $ \reg -> do
        registerSecret reg "abcd1234"
        maskSecrets reg "key=abcd1234 again=abcd1234" `shouldReturn` "key=*** again=***"

      it "masks a registered value embedded in a larger command string" $ \reg -> do
        registerSecret reg "d4k2GgGmiPQ6MLehdouDTPcMI+Ka0P9mtjcetOP/"
        maskSecrets reg "AWS_SECRET_ACCESS_KEY=\"d4k2GgGmiPQ6MLehdouDTPcMI+Ka0P9mtjcetOP/\" aws s3 sync"
          `shouldReturn` "AWS_SECRET_ACCESS_KEY=\"***\" aws s3 sync"

      it "registers short values too (spec 12.8 has no length exemption)" $ \reg -> do
        registerSecret reg "42"
        maskSecrets reg "num=42" `shouldReturn` "num=***"

      it "masks a short value only where it stands as a word of its own" $ \reg -> do
        registerSecret reg "x"
        maskSecrets reg "$ echo x nonexistent example x-ray xx" `shouldReturn` "$ echo *** nonexistent example ***-ray xx"

      it "masks a short number as a value, not inside a longer one" $ \reg -> do
        registerSecret reg "42"
        maskSecrets reg "num=42 port=8042 v42" `shouldReturn` "num=*** port=8042 v42"

      -- `$ echo #{tok}` would log `$ echo 'ab'\''c123'` in the clear:
      -- quoting rewrites the `'`, so the value is not a substring.
      it "masks a value holding ' as shell_quote writes it" $ \reg -> do
        registerSecret reg "ab'c12345"
        maskSecrets reg "$ echo 'ab'\\''c12345'" `shouldReturn` "$ echo '***'"
        maskSecrets reg "ab'c12345" `shouldReturn` "***"

      it "masks a value as a hole inside double quotes escapes it (spec 6.6)" $ \reg -> do
        registerSecret reg "p$ss\"word1"
        maskSecrets reg "$ echo \"token=p\\$ss\\\"word1\"" `shouldReturn` "$ echo \"token=***\""

      it "masks a value of 8 characters or more wherever it appears" $ \reg -> do
        registerSecret reg "hunter22"
        maskSecrets reg "pw=xhunter22x" `shouldReturn` "pw=x***x"

      it "does not register the empty string (a no-op match anyway)" $ \reg -> do
        registerSecret reg ""
        maskSecrets reg "anything at all" `shouldReturn` "anything at all"

      it "matches the longest registered value first to avoid partial masking" $ \reg -> do
        registerSecret reg "secret"
        registerSecret reg "secret-plus-more"
        maskSecrets reg "prefix secret-plus-more suffix" `shouldReturn` "prefix *** suffix"

      it "is a no-op for an unregistered value that happens to be short" $ \reg ->
        maskSecrets reg "us-west-1" `shouldReturn` "us-west-1"

      it "reflects registrations made after an earlier call" $ \reg -> do
        -- Guards the mutable-state hazard the IO signature exists for:
        -- an earlier result must never be reused for a later call.
        maskSecrets reg "value=late-secret" `shouldReturn` "value=late-secret"
        registerSecret reg "late-secret"
        maskSecrets reg "value=late-secret" `shouldReturn` "value=***"

      -- Two runs in one process (issue #285): an embedded program, the
      -- REPL, a test.
      it "keeps one run's secrets out of another's registry" $ \reg -> do
        other <- newSecretRegistry
        registerSecret reg "run-one-secret"
        maskSecrets other "value=run-one-secret" `shouldReturn` "value=run-one-secret"
        maskSecrets reg "value=run-one-secret" `shouldReturn` "value=***"

    describe "multi-line secrets (spec 12.8)" $ do
      let pem = "-----BEGIN PRIVATE KEY-----\nMIIEvQIBADANBgkqhkiG9w0BAQEFAASC\r\nq1w2e3\n-----END PRIVATE KEY-----\n"
      it "masks each line of the value, as output is relayed a line at a time" $ \reg -> do
        registerSecret reg pem
        maskSecrets reg "MIIEvQIBADANBgkqhkiG9w0BAQEFAASC" `shouldReturn` "***"
        maskSecrets reg "-----BEGIN PRIVATE KEY-----" `shouldReturn` "***"
      it "still masks the whole value where it appears whole" $ \reg -> do
        registerSecret reg pem
        maskSecrets reg ("key=" <> pem) `shouldReturn` "key=***"
      it "does not register a line shorter than 8 characters on its own" $ \reg -> do
        registerSecret reg pem
        maskSecrets reg "q1w2e3" `shouldReturn` "q1w2e3"
      it "keeps a single-line secret whole, however short" $ \reg -> do
        registerSecret reg "q1w2"
        maskSecrets reg "q1w2" `shouldReturn` "***"

    describe "masking values and failures (spec 12.8)" $ do
      it "masks every string a value holds, map keys included" $ \reg -> do
        registerSecret reg "tok-123"
        let v = VRecord (Map.fromList [("args", VArray (V.fromList [VString "a tok-123"])), ("m", VMap (Map.fromList [("tok-123", VNumber 1)]))])
        masked <- maskValue reg v
        masked `shouldBe` VRecord (Map.fromList [("args", VArray (V.fromList [VString "a ***"])), ("m", VMap (Map.fromList [("***", VNumber 1)]))])
      it "masks a failure's error value and frames, keeping its code" $ \reg -> do
        registerSecret reg "tok-123"
        let lf = LaskFailure (Just ERuntimeCommandNonzero) (errorValue 1 "denied for tok-123\n") ["deploy (main.lask)"] Nothing
        masked <- maskFailure reg lf
        masked `shouldBe` LaskFailure (Just ERuntimeCommandNonzero) (errorValue 1 "denied for ***\n") ["deploy (main.lask)"] Nothing

  -- Laws over generated secrets and text. Each case starts from an empty
  -- registry of its own.
  describe "masking laws (spec 12.8)" $ do
    prop "a secret of 8 characters or more is gone, whatever surrounds it" $ \(Secret s) (Noise a) (Noise b) -> ioProperty $ do
      out <- registered [s] (\reg -> maskSecrets reg (a <> s <> b))
      pure (counterexample (T.unpack out) (not (s `T.isInfixOf` out)))
    prop "no secret survives, however several are interleaved" $ \(Secrets ss) (Noise n) -> ioProperty $ do
      out <- registered ss (\reg -> maskSecrets reg (T.intercalate n (ss <> reverse ss)))
      pure (counterexample (T.unpack out) (not (any (\s -> s `T.isInfixOf` out) ss)))
    prop "masking what is masked changes nothing" $ \(Secrets ss) (Noise n) -> ioProperty $ do
      (masked, remasked) <- registered ss (\reg -> do o <- maskSecrets reg (T.intercalate n ss); t <- maskSecrets reg o; pure (o, t))
      pure (masked === remasked)
    prop "a value holds no secret once masked, in its strings or its keys" $ \(Secret s) (Noise n) -> ioProperty $ do
      v <- registered [s] (\reg -> maskValue reg (VRecord (Map.fromList [("k", VArray (V.fromList [VString (n <> s)])), ("m", VMap (Map.fromList [(KStr (s <> n), VString s)]))])))
      pure (counterexample (show v) (not (s `T.isInfixOf` T.pack (show v))))

-- | Run with exactly these secrets registered.
registered :: [T.Text] -> (SecretRegistry -> IO a) -> IO a
registered ss act = do
  reg <- newSecretRegistry
  mapM_ (registerSecret reg) ss
  act reg

-- | A secret long enough to be masked wherever it appears, of the
-- characters credentials are made of and some that quoting touches.
newtype Secret = Secret T.Text deriving (Show)

instance Arbitrary Secret where
  arbitrary = Secret . T.pack <$> (chooseInt (8, 24) >>= \n -> vectorOf n (elements (['a' .. 'f'] <> ['0' .. '3'] <> "+/=_-'\"\\$ ")))

newtype Secrets = Secrets [T.Text] deriving (Show)

instance Arbitrary Secrets where
  arbitrary = Secrets . map (\(Secret s) -> s) <$> resize 3 (listOf1 arbitrary)

-- | Text around a secret, from the same characters, so that it may
-- run into the secret on either side.
newtype Noise = Noise T.Text deriving (Show)

instance Arbitrary Noise where
  arbitrary = Noise . T.pack <$> resize 10 (listOf (elements (['a' .. 'f'] <> ['0' .. '3'] <> "*=\n ")))

