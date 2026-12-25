{-# LANGUAGE OverloadedStrings #-}

-- | Runtime values (spec 8.2) and the failure exception (8.10).
module Language.Lask.Runtime.Value
  ( Value (..),
    MapKey (..),
    keyValue,
    valueKey,
    keyText,
    numberKey,
    stringMap,
    textKeyed,
    stringKeyed,
    EnvValue (..),
    withRunOptions,
    imageParams,
    isRunnableOnly,
    Closure (..),
    AsyncHandle (..),
    Scope,
    LaskFailure (..),
    pushFrame,
    failedAt,
    valueEq,
    stringify,
    formatNumber,
    quoteString,
    arithResult,
    divNumber,
    remainder,
    errorValue,
    runtimeFailure,
    ioFailure,
    userFailure,
    typeNameOf,
  )
where

import Control.Concurrent.Async (Async)
import Control.Exception (Exception, throwIO)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (FPFormat (Fixed), Scientific, formatScientific, isInteger)
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import Language.Lask.Core.AST (Lam)
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.Number (fitNumber)
import Language.Lask.Number.Exact (quotient)
import Language.Lask.Span (Span (..))
import Numeric (showHex)

data Value
  = VNumber !Scientific
  | VString !Text
  | VBool !Bool
  | VNull
  | VVoid
  | VArray !(Vector Value)
  | -- | A map (spec 4.2). Its keys are all of one keyable type, which
    -- the checker and @cast@ ensure (4.4, 15.8).
    VMap !(Map MapKey Value)
  | VRecord !(Map Text Value)
  | VClosure !Closure
  | -- | Builtin function value, applied by name through the
    -- dispatcher.
    VBuiltin !Text
  | VAsync !AsyncHandle
  | VEnv !EnvValue
  deriving (Show)

-- | A key of a map: a value of a keyable type (spec 4.4). One map
-- holds keys of one type, so the order across the two constructors,
-- which 'Ord' needs, is never seen; within each it is the order of
-- 15.4, code points for a string and value for a number.
data MapKey = KStr !Text | KNum !Scientific
  deriving (Show, Eq, Ord)

-- | A string literal is a string key.
instance IsString MapKey where
  fromString = KStr . T.pack

-- | The value a key is.
keyValue :: MapKey -> Value
keyValue k = case k of
  KStr t -> VString t
  KNum n -> VNumber n

-- | The key a value is, when it is of a keyable type.
valueKey :: Value -> Maybe MapKey
valueKey v = case v of
  VString t -> Just (KStr t)
  VNumber n -> Just (KNum n)
  _ -> Nothing

-- | The text a key is written as (spec 13.1): a string as itself, a
-- number as its canonical text.
keyText :: MapKey -> Text
keyText k = case k of
  KStr t -> t
  KNum n -> formatNumber n

-- | The number a key's text is the canonical text of (spec 15.8):
-- only the text 'keyText' writes reads back, so that writing and
-- reading a number-keyed map are each other's inverse.
numberKey :: Text -> Maybe Scientific
numberKey t = case reads (T.unpack t) :: [(Scientific, String)] of
  [(n, "")] | formatNumber n == t -> Just n
  _ -> Nothing

-- | A string-keyed map.
stringMap :: Map Text Value -> Value
stringMap = VMap . Map.mapKeysMonotonic KStr

-- | A map's entries under the text of their keys, in the order of the
-- keys: for the maps whose keys are strings (spec 10.2), and for
-- writing one out (13.1).
textKeyed :: Map MapKey Value -> [(Text, Value)]
textKeyed m = [(keyText k, v) | (k, v) <- Map.toAscList m]

-- | A map's entries by their string keys, when every key is a string:
-- the maps a record may be read from (spec 15.8), and the ones that
-- have a text form apart from their values.
stringKeyed :: Map MapKey Value -> Maybe (Map Text Value)
stringKeyed m = Map.fromDistinctAscList <$> traverse one (Map.toAscList m)
  where
    one (k, x) = case k of
      KStr t -> Just (t, x)
      KNum _ -> Nothing

-- | Structural equality via 'valueEq'; functions and async handles
-- compare unequal (they are never comparable in the language).
instance Eq Value where
  (==) = valueEq

data Closure = Closure
  { cloLam :: Lam,
    cloScope :: Scope,
    -- | The top-level declaration whose code wrote the lambda, whose
    -- access constraints cover what it runs (spec 10.11).
    cloOwner :: Maybe (FilePath, Text)
  }
  deriving (Show)

newtype AsyncHandle = AsyncHandle (Async Value)

instance Show AsyncHandle where
  show _ = "<async>"

-- | Environment value: kind and normalized constructor parameters
-- (spec 8.8). An option given @null@ is not set, and is not among the
-- parameters.
data EnvValue = EnvValue
  { envKind :: Text,
    envParams :: Map Text Value
  }
  deriving (Show)

-- | An environment with its run options (spec 8.8, 15.5). An option
-- given @null@ is not set. A @local@ environment takes none.
withRunOptions :: EnvValue -> [(Text, Value)] -> Either LaskFailure EnvValue
withRunOptions (EnvValue kind params) opts
  | kind == "local", not (null set) =
      Left (runtimeFailure ERuntimeValue "a local environment takes no run options")
  | otherwise = Right (EnvValue kind (Map.union (Map.fromList set) params))
  where
    set = [(k, v) | (k, v) <- opts, notNull v]
    notNull VNull = False
    notNull _ = True

-- | The parameters of an environment that name its image (spec 10.2);
-- any other is a run option.
imageParams :: [Text]
imageParams = ["image", "dockerfile", "context", "inputs", "build_args", "platform", "build_network"]

-- | Whether a value is a runnable and not an environment (spec 4.4):
-- one with a run option set, or the session of a @with_container@
-- (15.5). An environment is a runnable with no run options, so a
-- value with none is both.
isRunnableOnly :: EnvValue -> Bool
isRunnableOnly (EnvValue kind params) =
  kind == "session" || any (`notElem` imageParams) (Map.keys params)

type Scope = Map Text Value

-- | Structural equality (spec 6.2, 8.8). Static checking guarantees
-- comparable operands; incomparable values compare unequal
-- defensively.
valueEq :: Value -> Value -> Bool
valueEq a b = case (a, b) of
  (VNumber x, VNumber y) -> x == y
  (VString x, VString y) -> x == y
  (VBool x, VBool y) -> x == y
  (VNull, VNull) -> True
  (VArray xs, VArray ys) ->
    V.length xs == V.length ys && V.and (V.zipWith valueEq xs ys)
  (VMap xs, VMap ys) -> mapEq xs ys
  (VRecord xs, VRecord ys) -> mapEq xs ys
  (VEnv (EnvValue k1 p1), VEnv (EnvValue k2 p2)) -> k1 == k2 && mapEq p1 p2
  _ -> False
  where
    mapEq xs ys =
      Map.keysSet xs == Map.keysSet ys
        && and (Map.elems (Map.intersectionWith valueEq xs ys))

-- | A string as an interpreted string literal of the program writes it
-- (spec 3): quotes and backslashes escaped, the escapes the language
-- has for a newline, a return and a tab, @\\u{...}@ for any other
-- control character, and a @#@ before a @{@ escaped, so that it does
-- not read as an interpolation.
--
-- >>> quoteString "a\"b\\c\n日\0#{x}"
-- "\"a\\\"b\\\\c\\n\26085\\u{0}\\u{23}{x}\""
quoteString :: Text -> Text
quoteString s = "\"" <> T.concat (go (T.unpack s)) <> "\""
  where
    go cs = case cs of
      [] -> []
      '#' : rest@('{' : _) -> "\\u{23}" : go rest
      c : rest -> one c : go rest
    one c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _
        | c < ' ' || c == '\DEL' -> "\\u{" <> T.pack (showHex (fromEnum c) "") <> "}"
        | otherwise -> T.singleton c

-- | Canonical number formatting: integers without a fraction part.
formatNumber :: Scientific -> Text
formatNumber n
  | isInteger n = T.pack (formatScientific Fixed (Just 0) n)
  | otherwise = T.pack (formatScientific Fixed Nothing n)

-- | The result of an arithmetic operation, which fails with
-- @E-RUNTIME-VALUE@ when it is beyond the range of Number (spec 4.1),
-- and is 0 when it is too small to tell from zero.
arithResult :: Text -> Scientific -> IO Scientific
arithResult what n = maybe (throwIO (outOfRange what)) pure (fitNumber n)

outOfRange :: Text -> LaskFailure
outOfRange what = runtimeFailure ERuntimeValue ("the result of " <> what <> " is outside the range of Number (about 1.8e308)")

-- | @a / b@ for a nonzero @b@ (spec 6.2), which fails when it is beyond
-- the range of Number.
divNumber :: Text -> Scientific -> Scientific -> IO Scientific
divNumber what a b = arithResult what (quotient a b)

-- | @mod(a, b)@ for a nonzero @b@ (spec 15.2): @a - b * floor(a / b)@
-- of the numbers themselves, exactly.
remainder :: Scientific -> Scientific -> Scientific
remainder a b = a - b * fromInteger (floor (toRational a / toRational b))

-- | Text used by string\/command interpolation (spec 6.6).
stringify :: Value -> Text
stringify v = case v of
  VString t -> t
  VNumber n -> formatNumber n
  VBool True -> "true"
  VBool False -> "false"
  VNull -> "null"
  other -> T.pack (show other) -- non-stringifiable values are rejected statically

typeNameOf :: Value -> Text
typeNameOf v = case v of
  VNumber _ -> "Number"
  VString _ -> "String"
  VBool _ -> "Bool"
  VNull -> "Null"
  VVoid -> "Void"
  VArray _ -> "Array"
  VMap _ -> "Map"
  VRecord _ -> "Record"
  VClosure _ -> "Function"
  VBuiltin _ -> "Function"
  VAsync _ -> "AsyncHandle"
  VEnv e
    | isRunnableOnly e -> "Runnable"
    | otherwise -> "Environment"

-- Failures ---------------------------------------------------------------

-- | A Lask failure in flight: the user-visible @Error@ record value
-- (spec 8.10) plus the machine-readable code for diagnostics and
-- events (14 章), and the function-call stack collected while the
-- failure propagates (12.3). @fail(err)@ keeps the user's error value
-- and has no specific code.
data LaskFailure = LaskFailure
  { lfCode :: Maybe ErrorCode,
    lfError :: Value,
    -- | Innermost first: @name (module:line:col)@ labels.
    lfFrames :: [Text],
    -- | Where in the innermost function not yet in 'lfFrames' the
    -- failure arose or passed through: the failing expression, or the
    -- call it came out of. The frame of that function takes it.
    lfAt :: Maybe Span
  }
  deriving (Show, Eq)

instance Exception LaskFailure

-- | Record a propagation frame on a failure (spec 12.3), which takes
-- the position the failure is at; the caller's frame gets its own.
pushFrame :: Text -> LaskFailure -> LaskFailure
pushFrame frame lf = lf {lfFrames = lfFrames lf <> [frame], lfAt = Nothing}

-- | The expression a failure comes out of, unless one inside it was
-- already recorded (spec 12.4).
failedAt :: Span -> LaskFailure -> LaskFailure
failedAt sp lf = case (lfAt lf, sp) of
  (Nothing, Span {}) -> lf {lfAt = Just sp}
  _ -> lf

-- | Construct an @Error@ record value.
errorValue :: Scientific -> Text -> Value
errorValue code msg =
  VRecord (Map.fromList [("code", VNumber code), ("message", VString msg)])

-- | Runtime error: default code 2 (spec 8.10).
runtimeFailure :: ErrorCode -> Text -> LaskFailure
runtimeFailure code msg = LaskFailure (Just code) (errorValue 2 msg) [] Nothing

-- | External I\/O error: default code 3 (spec 8.10).
ioFailure :: ErrorCode -> Text -> LaskFailure
ioFailure code msg = LaskFailure (Just code) (errorValue 3 msg) [] Nothing

-- | @fail(err)@: the error value is used as-is.
userFailure :: Value -> LaskFailure
userFailure v = LaskFailure Nothing v [] Nothing
