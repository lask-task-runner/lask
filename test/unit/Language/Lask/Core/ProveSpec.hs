{-# LANGUAGE OverloadedStrings #-}

-- | The prover of refinements (spec 4.7) against evaluation: what it
-- proves holds of every value tried, and what it refutes of none. The
-- programs are random functions of one number whose result is refined
-- by a random predicate; the number is whole in some.
module Language.Lask.Core.ProveSpec (spec) where

import Control.Exception (evaluate)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Scientific (Scientific, formatScientific)
import qualified Data.Scientific as Sci
import Text.Read (readMaybe)
import Language.Lask.Core.Prove (Verdict (..), proveDecl)
import Language.Lask.Elaborate (CoreProgram (..), elaborateProgram)
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.Module.Loader (loadProgramWith)
import Language.Lask.Module.Resolve (validateProgram)
import Support.Eval (evalWith)
import System.Timeout (timeout)
import Test.Hspec
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, monitor, run)

spec :: Spec
spec = describe "proveDecl" $ do
  it "proves only what holds of every value, and refutes only what holds of none" $
    withMaxSuccess 150 . property $ \(Program param body predicate) -> monadicIO $ do
      let src = programOf param body predicate
          tried = samplesOf param
      verdicts <- run (verdictsOf src)
      outcomes <- run (mapM (outcome src) tried)
      monitor (counterexample (T.unpack src) . counterexample (show (verdicts, zip tried outcomes)))
      monitor (classify (verdicts == [Proven]) "proven" . classify (verdicts == [Refuted]) "refuted")
      assert $ case verdicts of
        [Proven] -> Broken `notElem` outcomes
        [Refuted] -> Holds `notElem` outcomes
        _ -> True

  it "proves only what holds of every array built, and refutes only what holds of none" $
    withMaxSuccess 150 . property $ \(Iteration src tried) -> monadicIO $ do
      verdicts <- run (verdictsOf src)
      outcomes <- run (mapM (outcome src) tried)
      monitor (counterexample (T.unpack src) . counterexample (show (verdicts, zip tried outcomes)))
      monitor (classify (verdicts == [Proven]) "proven" . classify (verdicts == [Refuted]) "refuted")
      assert $ case verdicts of
        [Proven] -> Broken `notElem` outcomes
        [Refuted] -> Holds `notElem` outcomes
        _ -> True

  it "proves of a reduce only what holds of every array reduced" $
    withMaxSuccess 200 . property $ \(Reduce src tried) -> monadicIO $ do
      verdicts <- run (verdictsOf src)
      outcomes <- run (mapM (outcome src) tried)
      monitor (counterexample (T.unpack src) . counterexample (show (verdicts, zip tried outcomes)))
      monitor (classify (verdicts == [Proven]) "proven" . classify (verdicts == [Refuted]) "refuted")
      assert $ case verdicts of
        [Proven] -> Broken `notElem` outcomes
        [Refuted] -> Holds `notElem` outcomes
        _ -> True

  it "knows of the string and array built-ins only what holds when run" $
    withMaxSuccess 300 . property $ \(Builtins src tried) -> monadicIO $ do
      verdicts <- run (verdictsOf src)
      outcomes <- run (mapM (outcome src) tried)
      monitor (counterexample (T.unpack src) . counterexample (show (verdicts, zip tried outcomes)))
      monitor (classify (verdicts == [Proven]) "proven" . classify (verdicts == [Refuted]) "refuted")
      assert $ case verdicts of
        [Proven] -> Broken `notElem` outcomes
        [Refuted] -> Holds `notElem` outcomes
        _ -> True

  it "shows only values under which the check fails when run" $
    withMaxSuccess 150 . property $ \(Program param body predicate) -> monadicIO $ do
      let src = programOf param body predicate
      verdicts <- run (verdictsOf src)
      case verdicts of
        [Unproven (Just [("n", v)])] | not ("\8230" `T.isInfixOf` v) -> do
          r <- run (outcome src v)
          monitor (counterexample (T.unpack src) . counterexample (show (v, r)))
          assert (r == Broken)
        _ -> pure ()

  it "gives values under which an unproven result breaks" $ do
    verdicts <- verdictsOf (program "n * 2 - 1" "it > 0")
    case verdicts of
      [Unproven (Just [("n", v)])] -> do
        r <- outcome (program "n * 2 - 1" "it > 0") v
        r `shouldBe` Broken
      other -> expectationFailure (show other)

  it "shows a number briefly when a brief one breaks it too" $
    verdictsOf (program "n > 0 ? n * 2 - 1 : 1" "it > 0")
      `shouldReturn` [Unproven (Just [("n", "0.5")])]

  it "shows a very small number with an exponent" $
    verdictsOf (program "n > 0 ? n * n : 1" "it > 0")
      `shouldReturn` [Unproven (Just [("n", "2e-162")])]

  it "decides a floor of a product within seconds" $ do
    -- With the exact range of a Number, Z3 took over thirty seconds on
    -- this within its resource limit.
    r <- timeout 10000000 (verdictsOf (program "floor(n * n)" "floor(it) == it") >>= evaluate . length . show)
    r `shouldSatisfy` (/= Nothing)

  it "shows no values that break only a quotient left unknown" $
    -- 1 is never odd, though some unknown quotient lets (n + 1) / d
    -- make it so, of a divisor d that is 2 but not a literal: 1 is not
    -- shown. It is proven since a quotient of a number by itself is
    -- known to be 1.
    verdictsOf (program "floor(n) == n && floor((n + 1) / (n * 0 + 2)) * 2 != n + 1 ? n : 2" "it != 1")
      `shouldReturn` [Proven]

  it "knows a quotient of a literal divisor of twos and fives exactly (spec 6.2)" $ do
    verdictsOf (program "floor(n) == n && floor(n / 2) * 2 != n ? n : 1" "it != 0")
      `shouldReturn` [Proven]
    verdictsOf (programOf "Number where it == 100000000000000000001" "n / 1" "it == 100000000000000000001") `shouldReturn` [Proven]
    verdictsOf (programOf "Number where it == 7" "n / 0.25 / 4" "it == 7") `shouldReturn` [Proven]

  it "knows a quotient of any other literal divisor within its 34 significant digits" $ do
    verdictsOf (programOf "Number where it >= 0 && it <= 100" "n / 3" "it >= 0 && it <= 34") `shouldReturn` [Proven]
    verdictsOf (programOf "Number where it > 0" "n / 3" "it >= 0") `shouldReturn` [Proven]

  it "shows values that a quotient leads to, as division gives it" $ do
    let src = program "floor(n) == n && floor(n / 2) * 2 == n ? n : 1" "it < 7"
    verdicts <- verdictsOf src
    case verdicts of
      [Unproven (Just [("n", v)])] -> outcome src v `shouldReturn` Broken
      other -> expectationFailure (show other)

  it "looks again for values when division is exact at those found first" $ do
    -- Z3 first finds 1 or 2, at which 1 / n * n is 1: what division
    -- gives there is told, and a divisor that rounds, as 3, is found.
    let src = programOf "Number where is_integer(it) && it >= 1" "1 / n * n" "it >= 1"
    verdicts <- verdictsOf src
    case verdicts of
      [Unproven (Just [("n", v)])] -> outcome src v `shouldReturn` Broken
      other -> expectationFailure (show other)

  it "shows a whole number so large that a quotient of it rounds to 1" $ do
    -- n / (n + 1) is below 1, and rounds to 1 once n is 2e34 or more.
    let src = programOf "Number where is_integer(it) && it >= 0" "n / (n + 1)" "it < 1"
    verdicts <- verdictsOf src
    case verdicts of
      [Unproven (Just [("n", v)])] -> outcome src v `shouldReturn` Broken
      other -> expectationFailure (show other)

  it "shows no values a remainder of a divisor not a literal only seems to reach" $
    -- mod(n, n) is 0, so mod(100, 0) fails for every n.
    showsOnlyBroken "mod(mod(floor(100), mod(n, n)), min(n, floor(1)))" "!(is_integer(it))"

  it "compares values of more cases than are compared case by case" $
    -- At 100 the condition holds and the division by mod(65535, 3), 0,
    -- fails: an unknown condition let 100 seem to reach the else.
    showsOnlyBroken
      "((clamp(n, 1, 100) + (2 == n ? n : n)) != ((n * n) < floor(0.5) ? abs(n) : ceil(n)) ? (mod(1, n) / mod(65535, 3)) : (floor(n) / n))"
      "mod(it, 2) == 0"

  it "shows values under which a quotient breaks the check" $
    verdictsOf (program "n / 2" "it > 0")
      `shouldReturn` [Unproven (Just [("n", "0")])]

  it "proves the parity of products of whole numbers" $ do
    let parity = programOf whole
    verdictsOf (parity "n * n - n" "mod(it, 2) == 0") `shouldReturn` [Proven]
    verdictsOf (parity "(2 * n + 1) * (2 * n + 3)" "is_integer(it) && mod(it, 2) == 1") `shouldReturn` [Proven]
    verdictsOf (parity "mod(n * n * 3 + 1, 3)" "it == 1") `shouldReturn` [Proven]

  it "proves no more of whole numbers than holds of them" $ do
    let parity = programOf whole
    verdictsOf (parity "n * n" "mod(it, 2) == 0") `shouldNotReturn` [Proven]
    verdictsOf (parity "mod(n, -3)" "it >= 0") `shouldNotReturn` [Proven]
    verdictsOf (parity "n / 2" "is_integer(it)") `shouldNotReturn` [Proven]

  it "refutes what no value of the parameters it reads satisfies, whatever the others are" $ do
    let src rest =
          T.unlines
            [ "type Even = Number where is_integer(it) && mod(it, 2) == 0",
              "f(a: Even" <> rest <> "): Even = a + 1"
            ]
    verdictsOf (src "") `shouldReturn` [Refuted]
    verdictsOf (src ", b: Even") `shouldReturn` [Refuted]
    verdictsOf (src ", b: Even, c: Number where mod(it, 3) == 1") `shouldReturn` [Refuted]
    -- No way reaches it: a parameter no value satisfies.
    verdictsOf (src ", b: Number where it > 0 && it < 0") `shouldReturn` [Proven]

-- | That any values shown for @f@ break its check when it runs at them.
showsOnlyBroken :: Text -> Text -> Expectation
showsOnlyBroken body predicate = do
  let src = program body predicate
  verdicts <- verdictsOf src
  case verdicts of
    [Unproven (Just [("n", v)])] | not ("\8230" `T.isInfixOf` v) -> outcome src ("to_number(\"" <> v <> "\")") `shouldReturn` Broken
    _ -> pure ()

-- | What evaluating @f@ at a value gave: its result, its check failing,
-- or a failure before the check, which never reached it.
data Outcome = Holds | Broken | Unreached
  deriving (Show, Eq)

program :: Text -> Text -> Text
program = programOf "Number"

programOf :: Text -> Text -> Text -> Text
programOf param body predicate =
  T.unlines
    [ "type T = Number where " <> predicate,
      "f(n: " <> param <> "): T = " <> body
    ]

verdictsOf :: Text -> IO [Verdict]
verdictsOf src = do
  r <- loadProgramWith (\p -> pure (if p == "main.lask" then Right src else Left "not found")) "main.lask"
  case r of
    Left ds -> fail (show ds)
    Right prog -> case validateProgram prog >>= elaborateProgram prog of
      Left ds -> fail (show ds)
      Right core -> case Map.lookup ("main.lask", "f") (cpDecls core) of
        Just cd -> pure (map snd (proveDecl core cd))
        Nothing -> fail ("f did not elaborate:\n" <> T.unpack src)

outcome :: Text -> Text -> IO Outcome
outcome src v = do
  r <- evalWith (\_ _ _ -> fail "no commands") (src <> "probe(): Any = f(" <> asLiteral v <> ")\n") "probe"
  pure $ case r of
    Right _ -> Holds
    Left (Just ERuntimeRefinement, _) -> Broken
    Left _ -> Unreached

-- | A value as a literal of Lask, which has no exponent: a number shown
-- as @-2e-162@ is written out in full.
asLiteral :: Text -> Text
asLiteral v = case readMaybe (T.unpack v) :: Maybe Scientific of
  Just n -> T.pack (formatScientific Sci.Fixed Nothing n)
  Nothing -> v

-- | The values tried: whole and fractional, around the bounds the
-- generated literals name, and the least magnitude of a Number, where
-- arithmetic rounds to zero (spec 4.1).
samples :: [Text]
samples =
  ["0", "1", "2", "3", "7", "100", "65535", "65536", "0.5", "2.5", "1000000"]
    <> map ("0 - " <>) ["1", "2", "0.5", "7", "100"]
    <> [tiny, "0 - " <> tiny]
  where
    tiny = "0." <> T.replicate 323 "0" <> "5"

-- | The values tried of a parameter: the whole ones, of a whole one.
samplesOf :: Text -> [Text]
samplesOf param
  | param == whole = ["0", "1", "2", "3", "7", "100", "65535", "65536", "1000000"] <> map ("0 - " <>) ["1", "2", "3", "7", "100"]
  | otherwise = samples

whole :: Text
whole = "Number where is_integer(it)"

-- Generators --------------------------------------------------------------

-- | A function that builds an array from one it is given, by @map@ or
-- @filter@, whose result's elements are refined, and the arrays it is
-- tried at: of the elements of the samples, and empty, unless the
-- array given must not be.
data Iteration = Iteration Text [Text]
  deriving (Show)

instance Arbitrary Iteration where
  arbitrary = do
    param <- elements ["Number", whole]
    nonEmpty <- arbitrary
    body <- sized (expr . min 2)
    predicate <- sized (predicateOf . min 2)
    built <-
      oneof
        [ pure ("map(xs, \\(n) -> " <> body <> ")"),
          (\c -> "filter(xs, \\(n) -> " <> c <> ")") <$> comparison 1
        ]
    let src =
          T.unlines
            [ "type T = Number where " <> predicate,
              "type P = " <> param,
              "type A = Array<P>" <> (if nonEmpty then " where size(it) > 0" else ""),
              "f(xs: A): Array<T> = " <> built
            ]
        values = samplesOf param
        arrays =
          ["[]" | not nonEmpty]
            <> ["[" <> v <> "]" | v <- values]
            <> ["[" <> v <> ", " <> w <> "]" | (v, w) <- zip values (drop 3 values <> take 3 values)]
    pure (Iteration src arrays)

-- | A function that reduces an array it is given, whose result is
-- refined, and the arrays it is tried at.
data Reduce = Reduce Text [Text]
  deriving (Show)

instance Arbitrary Reduce where
  arbitrary = do
    param <- elements ["Number", whole, "Number where it >= 0"]
    initial <- literal
    body <- elements ["a + n", "max(a, n)", "a * n", "a - n", "min(a, n) + 1", "abs(a) + abs(n)", "floor(a + n)", "a + 1", "n", "a", "clamp(a + n, 0, 10)"]
    predicate <- sized (predicateOf . min 2)
    let src =
          T.unlines
            [ "type T = Number where " <> predicate,
              "type P = " <> param,
              "f(xs: Array<P>): T = reduce(xs, " <> initial <> ", \\(a, n) -> " <> body <> ")"
            ]
        values = filter (\v -> param /= "Number where it >= 0" || not ("0 - " `T.isPrefixOf` v || v == "-3")) (samplesOf param)
        arrays =
          ["[]"]
            <> ["[" <> v <> "]" | v <- values]
            <> ["[" <> v <> ", " <> w <> "]" | (v, w) <- zip values (drop 3 values <> take 3 values)]
            <> ["[" <> T.intercalate ", " (take 4 values) <> "]"]
    pure (Reduce src arrays)

-- | A function of a string through a string or array built-in, whose
-- result is refined by a predicate that may read the string, and the
-- strings it is tried at.
data Builtins = Builtins Text [Text]
  deriving (Show)

instance Arbitrary Builtins where
  arbitrary = do
    let lit = elements ["\"\"", "\"a\"", "\"ab\"", "\"\\n\"", "\"-\"", "\" \""]
        num = elements ["0", "1", "2", "5", "-1", "1.5"]
        str = oneof [pure "n", lit]
    guarded <- arbitrary
    (result, body, predicate) <-
      oneof
        [ (,,) "String"
            <$> oneof
              [ (\a b -> "substring(n, " <> a <> ", " <> b <> ")") <$> num <*> num,
                elements ["trim(n)", "to_lower(n)", "to_upper(n)"],
                (\x k -> "repeat(" <> x <> ", " <> k <> ")") <$> str <*> num,
                (\f w p -> f <> "(n, " <> w <> ", " <> p <> ")") <$> elements ["pad_start", "pad_end"] <*> num <*> lit,
                (\a b -> "replace(n, " <> a <> ", " <> b <> ")") <$> lit <*> lit,
                (\x a -> "\"#{" <> x <> "}" <> a <> "\"") <$> elements ["n"] <*> elements ["", "/..", "x"],
                (\x -> "join(split(n, \",\"), " <> x <> ")") <$> lit,
                (\x -> "join([n, " <> x <> "], \",\")") <$> lit,
                pure "join(take(split(n, \"a\"), 0), \"x\")"
              ]
            <*> elements
              [ "!contains(it, \"\\n\")",
                "!contains(it, \"\\r\")",
                "length(it) <= length(n)",
                "contains(n, it)",
                "it == \"\"",
                "length(it) > 0",
                "starts_with(it, \"a\")",
                "ends_with(it, \"a\")",
                "!ends_with(it, \"/..\")",
                "it != n",
                "length(it) >= 2",
                "regex_full_test(it, \"[ab]*\")",
                "(it == \"\") == (n == \"\")"
              ],
          (,,) "Number"
            <$> ((\x -> "index_of(n, " <> x <> ")") <$> lit)
            <*> elements ["it >= -1", "it >= 0", "it < length(n)", "it == 0", "it <= length(n)"],
          (,,) "Array<String>"
            <$> oneof
              [ (\x -> "split(n, " <> x <> ")") <$> lit,
                (\k -> "take(split(n, \",\"), " <> k <> ")") <$> num,
                (\k -> "drop(split(n, \",\"), " <> k <> ")") <$> num,
                pure "reverse(split(n, \"a\"))",
                pure "concat_array(split(n, \",\"), [\"\"])"
              ]
            <*> elements ["size(it) <= length(n) + 1", "size(it) > 0", "size(it) == 1"]
        ]
    let body' = if guarded then "!contains(n, \"\\n\") ? " <> body <> " : " <> body else body
        src = "f(n: String): " <> result <> " where " <> predicate <> " = " <> body' <> "\n"
    pure (Builtins src ["\"\"", "\"a\"", "\"ab\"", "\" a \"", "\"a\\nb\"", "\"\\r\\n\"", "\"\\u{df}\"", "\"abab\"", "\"-\"", "\"a,b\"", "\"x/..\""])

data Program = Program Text Text Text
  deriving (Show)

instance Arbitrary Program where
  arbitrary = Program <$> elements ["Number", whole] <*> sized (expr . min 3) <*> sized (predicateOf . min 2)

literal :: Gen Text
literal = elements ["0", "1", "2", "3", "0.5", "100", "65535", "-3"]

expr :: Int -> Gen Text
expr 0 = frequency [(3, pure "n"), (1, literal)]
expr d =
  frequency
    [ (2, expr 0),
      (3, binary <$> elements ["+", "-", "*"] <*> expr (d - 1) <*> expr (d - 1)),
      (1, binary "/" <$> expr (d - 1) <*> expr (d - 1)),
      (1, call "floor" <$> sequence [expr (d - 1)]),
      (1, call "mod" <$> sequence [expr (d - 1), expr (d - 1)]),
      (1, call "ceil" <$> sequence [expr (d - 1)]),
      (1, call "abs" <$> sequence [expr (d - 1)]),
      (1, call <$> elements ["min", "max"] <*> sequence [expr (d - 1), expr (d - 1)]),
      (1, (\x -> call "clamp" [x, "1", "100"]) <$> expr (d - 1)),
      (2, conditional <$> comparison (d - 1) <*> expr (d - 1) <*> expr (d - 1))
    ]
  where
    conditional c a b = "(" <> c <> " ? " <> a <> " : " <> b <> ")"

-- | A predicate on @it@: no division by what may be zero, so that a
-- failure of the check is only ever the predicate not holding.
predicateOf :: Int -> Gen Text
predicateOf 0 =
  oneof
    [ (\op l -> "it " <> op <> " " <> l) <$> elements [">", ">=", "<", "<=", "==", "!="] <*> literal,
      pure "floor(it) == it",
      pure "is_integer(it)",
      pure "mod(it, 2) == 0",
      (\k r -> "mod(it, " <> k <> ") == " <> r) <$> elements ["3", "-2"] <*> elements ["0", "1", "-1"]
    ]
predicateOf d =
  frequency
    [ (2, predicateOf 0),
      (1, (\a b -> "(" <> a <> " && " <> b <> ")") <$> predicateOf (d - 1) <*> predicateOf (d - 1)),
      (1, (\a b -> "(" <> a <> " || " <> b <> ")") <$> predicateOf (d - 1) <*> predicateOf (d - 1)),
      (1, (\a -> "!(" <> a <> ")") <$> predicateOf (d - 1))
    ]

comparison :: Int -> Gen Text
comparison d = (\a op b -> a <> " " <> op <> " " <> b) <$> expr d <*> elements [">", ">=", "<", "<=", "==", "!="] <*> expr d

binary :: Text -> Text -> Text -> Text
binary op a b = "(" <> a <> " " <> op <> " " <> b <> ")"

call :: Text -> [Text] -> Text
call f as = f <> "(" <> T.intercalate ", " as <> ")"
