{-# LANGUAGE OverloadedStrings #-}

-- | Serialization of data values (spec chapter 13).
--
-- JSON is the canonical profile; @Void@\/@Environment@ become tagged
-- metadata objects and function values become 'FunctionRef' objects
-- (13.2). Deserialization ('valueFromJson') reads plain data only and
-- never restores tagged metadata (13.1 round-trip rules).
module Language.Lask.Serialize
  ( valueToJson,
    valueFromJson,
    JsonProblem (..),
    decodeJsonText,
    encodeValue,
    encodeValuePretty,
    functionRefJson,
    renderValueText,
    failureMessage,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Encode.Pretty as AP
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Decoding.ByteString.Lazy (lbsToTokens)
import Data.Aeson.Decoding.Tokens (TkArray (..), TkRecord (..), Tokens (..))
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific, normalize)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Language.Lask.Core.AST (Lam (..))
import Language.Lask.ErrorCode (ErrorCode (ERuntimeCommandNonzero))
import Language.Lask.Number (fitNumber)
import Language.Lask.Runtime.Value
import Language.Lask.Types (renderType)

-- | Convert a runtime value to its canonical JSON representation.
valueToJson :: Value -> A.Value
valueToJson v = case v of
  -- One number is one text (13.1): the 1 that 1.5 - 0.5 computes is
  -- held as 10e-1, which aeson would write 1.0, and is written 1.
  VNumber n -> A.Number (normalize n)
  VString t -> A.String t
  VBool b -> A.Bool b
  VNull -> A.Null
  VVoid -> A.object [("$type", A.String "Void")]
  VArray xs -> A.Array (V.map valueToJson xs)
  -- A key is written as its text (13.1): a number by its canonical
  -- text, which is what reading one back accepts (15.8).
  VMap m -> A.Object (KM.fromList [(AK.fromText k, valueToJson x) | (k, x) <- textKeyed m])
  VRecord m -> A.Object (KM.fromList [(AK.fromText k, valueToJson x) | (k, x) <- Map.toList m])
  VClosure (Closure lam _ _) -> functionRefJson lam
  VBuiltin name ->
    A.object
      [ ("$type", A.String "FunctionRef"),
        ("module", A.String "<builtin>"),
        ("name", A.String name)
      ]
  VAsync _ -> A.object [("$type", A.String "AsyncHandle")]
  -- A session is written as the environment it was started on (spec
  -- 13.1): its container is not a value outside the run.
  VEnv (EnvValue "session" params)
    | Just origin@(VEnv _) <- Map.lookup "origin" params -> valueToJson origin
  VEnv (EnvValue kind params) ->
    A.object
      -- A value with a run option is a runnable (spec 13.1); one with
      -- none is its environment, which is a runnable with no options.
      [ ("$type", A.String (if isRunnableOnly (EnvValue kind params) then "Runnable" else "Environment")),
        ("kind", A.String kind),
        ("params", A.Object (KM.fromList [(AK.fromText k, valueToJson x) | (k, x) <- Map.toList params]))
      ]

-- | 'FunctionRef' metadata (spec 13.2).
functionRefJson :: Lam -> A.Value
functionRefJson lam =
  A.object $
    [ ("$type", A.String "FunctionRef"),
      ("module", A.String (T.pack (lamModule lam))),
      ("name", A.String (lamName lam)),
      ("arity", A.Number (fromIntegral arity)),
      ("type", A.String (renderType (lamType lam)))
    ]
      <> [("variadic", A.Bool True) | variadic]
  where
    arity = length (lamPositional lam) + (if variadic then 1 else 0)
    variadic = maybe False (const True) (lamVariadic lam)

-- | Read plain JSON data as a value: objects become records
-- (consistently, spec 15.8); tagged metadata is not special-cased. A
-- number beyond the range of Number (4.1) is not read: the result is
-- the first such number.
valueFromJson :: A.Value -> Either Scientific Value
valueFromJson v = case v of
  A.Number n -> maybe (Left n) (Right . VNumber) (fitNumber n)
  A.String t -> Right (VString t)
  A.Bool b -> Right (VBool b)
  A.Null -> Right VNull
  A.Array xs -> VArray <$> traverse valueFromJson xs
  A.Object o ->
    VRecord . Map.fromList <$> traverse (\(k, x) -> (,) (AK.toText k) <$> valueFromJson x) (KM.toList o)

-- | Why a text is not the JSON of a value.
data JsonProblem
  = NotJson Text
  | -- | An object gives a key twice (spec 13.1), and nothing says which
    -- value it means.
    DuplicateKey Text
  | -- | A number beyond the range of Number (spec 4.1).
    BeyondNumber Scientific
  deriving (Show, Eq)

decodeJsonText :: Text -> Either JsonProblem Value
decodeJsonText t = do
  j <- first (NotJson . T.pack) (A.eitherDecode bytes)
  maybe (Right ()) (Left . DuplicateKey) (duplicateKey (lbsToTokens bytes))
  first BeyondNumber (valueFromJson j)
  where
    bytes = BL.fromStrict (TE.encodeUtf8 t)

-- | The first key an object of a document gives twice. Reading the
-- document into a value drops one of the two, so this reads its tokens.
duplicateKey :: Tokens k e -> Maybe Text
duplicateKey = either Just (const Nothing) . value
  where
    -- What follows a value, unless it has such a key.
    value :: Tokens k e -> Either Text (Maybe k)
    value tk = case tk of
      TkLit _ k -> Right (Just k)
      TkText _ k -> Right (Just k)
      TkNumber _ k -> Right (Just k)
      TkArrayOpen a -> array a
      TkRecordOpen r -> object Set.empty r
      TkErr _ -> Right Nothing

    array :: TkArray k e -> Either Text (Maybe k)
    array a = case a of
      TkItem tk -> maybe (Right Nothing) array =<< value tk
      TkArrayEnd k -> Right (Just k)
      TkArrayErr _ -> Right Nothing

    object :: Set.Set A.Key -> TkRecord k e -> Either Text (Maybe k)
    object seen r = case r of
      TkPair key tk
        | key `Set.member` seen -> Left (AK.toText key)
        | otherwise -> maybe (Right Nothing) (object (Set.insert key seen)) =<< value tk
      TkRecordEnd k -> Right (Just k)
      TkRecordErr _ -> Right Nothing

encodeValue :: Value -> Text
encodeValue = TE.decodeUtf8 . BL.toStrict . A.encode . valueToJson

encodeValuePretty :: Value -> Text
encodeValuePretty = TE.decodeUtf8 . BL.toStrict . AP.encodePretty . valueToJson

-- | The @text@ profile (spec 13.1): strings unquoted, other values as
-- canonical JSON.
renderValueText :: Value -> Text
renderValueText v = case v of
  VString t -> t
  VNumber n -> formatNumber n
  VBool True -> "true"
  VBool False -> "false"
  VNull -> "null"
  other -> encodeValue other

-- | The user-visible message of a failure: the @message@ field of the
-- @Error@ record (spec 14.3), or the whole error value as JSON when
-- @fail@ was given something else (8.10).
--
-- It lives here rather than beside 'LaskFailure' because the fallback
-- needs 'encodeValue'.
--
-- A failed command's message is its stderr (6.6), which many tools
-- leave empty: a linter reports on stdout. Shown as it is, that is a
-- diagnostic with nothing after the code, so the message says what
-- happened instead. The error value is left alone; a program that
-- catches the failure still reads the empty stderr.
failureMessage :: LaskFailure -> Text
failureMessage lf = case lfError lf of
  VRecord m
    | Just (VString s) <- Map.lookup "message" m,
      lfCode lf == Just ERuntimeCommandNonzero,
      T.null (T.strip s) ->
        "the command exited with code "
          <> maybe "?" renderValueText (Map.lookup "code" m)
          <> " and wrote nothing to stderr; its output is in the command log"
    | Just (VString s) <- Map.lookup "message" m -> s
  other -> encodeValue other
