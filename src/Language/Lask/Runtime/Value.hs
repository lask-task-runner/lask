{-# LANGUAGE OverloadedStrings #-}

-- | Runtime values (spec 8.2) and the failure exception (8.10).
module Language.Lask.Runtime.Value
  ( Value (..),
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
    quotient,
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
import Data.Ratio (denominator, numerator)
import Data.Scientific (FPFormat (Fixed), Scientific, formatScientific, isInteger, scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import Language.Lask.Core.AST (Lam)
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.Number (fitNumber)
import Language.Lask.Span (Span (..))
import Numeric (showHex)

data Value
  = VNumber !Scientific
  | VString !Text
  | VBool !Bool
  | VNull
  | VVoid
  | VArray !(Vector Value)
  | VMap !(Map Text Value)
  | VRecord !(Map Text Value)
  | VClosure !Closure
  | -- | Builtin function value, applied by name through the
    -- dispatcher.
    VBuiltin !Text
  | VAsync !AsyncHandle
  | VEnv !EnvValue
  deriving (Show)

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
imageParams = ["image", "dockerfile", "context", "build_args", "platform", "build_network"]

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

-- | The quotient of a nonzero divisor: exact when its decimal ends, as
-- it always does of a divisor such as 2, 8, 10 or 0.25, and otherwise
-- rounded to 'quotientDigits' significant digits, half to even. Its
-- range is not checked.
--
-- >>> quotient 10 4
-- 2.5
-- >>> quotient 100000000000000000001 1
-- 1.00000000000000000001e20
-- >>> quotient 10 3
-- 3.333333333333333333333333333333333
-- >>> quotient 2 3
-- 0.6666666666666666666666666666666667
quotient :: Scientific -> Scientific -> Scientific
quotient a b = case ending r of
  Just q -> q
  Nothing -> significant quotientDigits r
  where
    r = toRational a / toRational b

-- | The significant digits of a quotient whose decimal does not end:
-- those of an IEEE 754 decimal128.
quotientDigits :: Int
quotientDigits = 34

-- | A rational as the decimal it is, when that ends: when its reduced
-- denominator has no prime factor but 2 and 5.
ending :: Rational -> Maybe Scientific
ending r
  | rest /= 1 = Nothing
  | otherwise = Just (scientific (numerator r * (10 ^ k `div` d)) (negate k))
  where
    d = denominator r
    (twos, afterTwos) = factor 2 d
    (fives, rest) = factor 5 afterTwos
    k = max twos fives
    factor p n
      | n `mod` p == 0 = let (c, m) = factor p (n `div` p) in (c + 1, m)
      | otherwise = (0 :: Int, n)

-- | A nonzero rational rounded to @p@ significant digits, half to even.
significant :: Int -> Rational -> Scientific
significant p r = scientific (round (r / 10 ^^ shift)) shift
  where
    shift = leading (abs r) - p + 1
    -- The exponent of the leading digit of a positive rational.
    leading x = settle (length (show (numerator x)) - length (show (denominator x)))
      where
        settle e
          | 10 ^^ e > x = settle (e - 1)
          | 10 ^^ (e + 1) <= x = settle (e + 1)
          | otherwise = e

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
