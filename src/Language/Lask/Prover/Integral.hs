{-# LANGUAGE OverloadedStrings #-}

-- | The whole numbers of a script, as a script of integers alone (spec
-- 4.7). The prover writes every Number as a real, and states that one
-- is whole with @is_int@; of reals and integers mixed, Z3 does not find
-- what it finds at once of integers alone, as that the product of an
-- even number is even. So when a script is not decided, the numbers it
-- shows to be whole are written as integers, and what the script says
-- of them is asked again of integers alone.
--
-- The script of integers is weaker than the one it is made from: each
-- of its assertions holds wherever the other's do, a whole number taken
-- as the integer it is. What it cannot state of integers, as what is
-- said of a number not known to be whole, of a string, or of the range
-- of a Number, it leaves out, so that when the script of integers
-- cannot hold, neither can the other. It is asked only to prove, then:
-- values it finds may break an assertion it left out.
module Language.Lask.Prover.Integral
  ( integral,
  )
where

import Control.Monad (guard)
import Data.Char (isDigit)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ratio (denominator, numerator, (%))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Prover.Smt (SExp (..), renderSExp, sexps)

-- | The script of integers of a script that declares and asserts, as
-- 'Language.Lask.Core.Prove' writes one.
--
-- >>> integral "(declare-fun a () Real)\n(assert (is_int a))\n(assert (not (is_int (* a a))))"
-- "(declare-fun a () Int)\n(assert true)\n(assert (not true))\n"
integral :: Text -> Text
integral script =
  T.unlines $
    [ renderSExp (SList [SAtom "declare-fun", SAtom v, SList [], SAtom (sortName s)])
    | (v, s) <- Map.toList sorts
    ]
      <> ["(assert " <> renderSExp (weak sorts True a) <> ")" | a <- asserted]
  where
    commands = sexps script
    declared = Map.fromList [(v, s) | SList [SAtom "declare-fun", SAtom v, SList [], SAtom s] <- commands]
    asserted = [a | SList [SAtom "assert", a] <- commands]
    -- Integers and booleans as declared, and the reals shown whole.
    sorts =
      Map.union
        (Map.fromList [(v, Whole) | v <- Set.toList (wholes declared asserted)])
        (Map.mapMaybe sortOf declared)
    sortOf s = case s of
      "Int" -> Just Whole
      "Bool" -> Just Truth
      _ -> Nothing

data Sort = Whole | Truth
  deriving (Eq)

sortName :: Sort -> Text
sortName Whole = "Int"
sortName Truth = "Bool"

type Sorts = Map.Map Text Sort

-- | The reals that every model of the assertions makes whole: those an
-- assertion says are, those it makes equal to a whole number, and those
-- it says are whole of whole numbers, until no more are found.
wholes :: Map.Map Text Text -> [SExp] -> Set.Set Text
wholes declared asserted = go Set.empty
  where
    reals = Map.keysSet (Map.filter (== "Real") declared)
    facts = concatMap conjuncts asserted
    go known =
      let sorts = Map.union (Map.fromSet (const Whole) known) (Map.fromList [(v, Whole) | (v, "Int") <- Map.toList declared])
          found = Set.fromList (mapMaybe (shown sorts) facts) `Set.intersection` reals
          known' = Set.union known found
       in if known' == known then known else go known'
    shown sorts f = case f of
      SList [SAtom "is_int", SAtom v] -> Just v
      SList [SAtom "=", SAtom v, e] | Just _ <- number sorts e -> Just v
      SList [SAtom "=", e, SAtom v] | Just _ <- number sorts e -> Just v
      SList [SAtom "=>", given, SList [SAtom "is_int", SAtom v]]
        | all (holds sorts) (conjuncts given) -> Just v
      _ -> Nothing
    -- What is said of whole numbers that they are whole.
    holds sorts f = case f of
      SAtom "true" -> True
      SList [SAtom "is_int", e] -> number sorts e /= Nothing
      _ -> False

conjuncts :: SExp -> [SExp]
conjuncts (SList (SAtom "and" : fs)) = concatMap conjuncts fs
conjuncts f = [f]

-- | A formula as one of integers that holds wherever it does, when it
-- is asserted (True), or that holds only where it does, when it is
-- denied (False).
weak :: Sorts -> Bool -> SExp -> SExp
weak sorts asserted f = case f of
  SList (SAtom "and" : fs) -> SList (SAtom "and" : map (weak sorts asserted) fs)
  SList (SAtom "or" : fs) -> SList (SAtom "or" : map (weak sorts asserted) fs)
  SList [SAtom "not", g] -> SList [SAtom "not", weak sorts (not asserted) g]
  SList [SAtom "=>", g, h] -> SList [SAtom "=>", weak sorts (not asserted) g, weak sorts asserted h]
  SList [SAtom "ite", c, g, h]
    | Just c' <- formula sorts c -> SList [SAtom "ite", c', weak sorts asserted g, weak sorts asserted h]
  _ -> fromMaybe (SAtom (if asserted then "true" else "false")) (formula sorts f)

-- | A formula as the same one of integers, when it is one of whole
-- numbers and booleans alone.
formula :: Sorts -> SExp -> Maybe SExp
formula sorts f = case f of
  SAtom "true" -> Just f
  SAtom "false" -> Just f
  SAtom v | Map.lookup v sorts == Just Truth -> Just f
  SList (SAtom c : fs)
    | c `elem` ["and", "or", "not", "=>", "xor"] -> SList . (SAtom c :) <$> traverse (formula sorts) fs
  SList [SAtom "ite", c, g, h] -> (\c' g' h' -> SList [SAtom "ite", c', g', h']) <$> formula sorts c <*> formula sorts g <*> formula sorts h
  SList [SAtom "is_int", e] -> SAtom "true" <$ number sorts e
  SList (SAtom c : xs@(_ : _ : _))
    | c `elem` ["=", "distinct"],
      Just xs' <- traverse (number sorts) xs ->
        Just (SList (SAtom c : xs'))
    | c `elem` ["=", "distinct"] -> SList . (SAtom c :) <$> traverse (formula sorts) xs
  SList [SAtom c, x, y]
    | c `elem` ["<", "<=", ">", ">="] -> case (number sorts x, number sorts y) of
        (Just x', Just y') -> Just (SList [SAtom c, x', y'])
        (Just x', Nothing) -> beside c x' y
        (Nothing, Just y') -> beside (flipped c) y' x
        _ -> Nothing
  _ -> Nothing
  where
    flipped c = case c of
      "<" -> ">"
      "<=" -> ">="
      ">" -> "<"
      _ -> "<="
    -- A whole number against the least magnitude of a Number, which is
    -- above 0 and below 1 (the bounds of 'Language.Lask.Core.Prove'):
    -- below it is at most 0, and above it at least 1.
    beside :: Text -> SExp -> SExp -> Maybe SExp
    beside c x e = do
      sign <- tiny e
      let at op k = SList [SAtom op, x, int k]
      pure $ case (c, sign) of
        ("<", 1) -> at "<=" 0
        ("<=", 1) -> at "<=" 0
        (">", 1) -> at ">=" 1
        (">=", 1) -> at ">=" 1
        ("<", _) -> at "<=" (-1)
        ("<=", _) -> at "<=" (-1)
        (">", _) -> at ">=" 0
        _ -> at ">=" 0
    tiny :: SExp -> Maybe Int
    tiny e = case e of
      SAtom "num.tiny" -> Just 1
      SList [SAtom "-", SAtom "num.tiny"] -> Just (-1)
      _ -> Nothing

-- | A number as the same integer, when it is whole of whole numbers.
number :: Sorts -> SExp -> Maybe SExp
number sorts e = case e of
  _ | Just r <- constant e -> int <$> wholeOf r
  SAtom v | Map.lookup v sorts == Just Whole -> Just e
  SList (SAtom c : xs@(_ : _))
    | c `elem` ["+", "-", "*"] -> remainderOf . SList . (SAtom c :) <$> traverse (number sorts) xs
  SList [SAtom "to_real", x] -> number sorts x
  -- The floor of a quotient by a whole constant: the integer quotient,
  -- which rounds down when the divisor is positive.
  SList [SAtom "to_int", SList [SAtom "/", x, d]]
    | Just k <- wholeOf =<< constant d,
      k /= 0,
      Just x' <- number sorts x ->
        Just $
          if k > 0
            then SList [SAtom "div", x', int k]
            else SList [SAtom "div", SList [SAtom "-", x'], int (negate k)]
  SList [SAtom "to_int", x] -> number sorts x
  SList [SAtom "ite", c, x, y] -> (\c' x' y' -> SList [SAtom "ite", c', x', y']) <$> formula sorts c <*> number sorts x <*> number sorts y
  _ -> Nothing

-- | A number less the product of a positive constant and its quotient
-- by the constant, rounded down, as the remainder it is (15.2): Z3
-- reasons of @mod@ far better than of the same written with @div@.
remainderOf :: SExp -> SExp
remainderOf e = case e of
  SList [SAtom "-", x, SList [SAtom "*", k, SList [SAtom "div", x', k']]]
    | x == x', k == k', Just _ <- constant k -> SList [SAtom "mod", x, k]
  _ -> e

-- | A constant as the prover writes one ('Language.Lask.Prover.Smt.realLit').
constant :: SExp -> Maybe Rational
constant e = case e of
  SAtom a -> case T.splitOn "." a of
    [i] | digits i -> Just (fromInteger (read (T.unpack i)))
    [i, f] | digits i, digits f -> Just (read (T.unpack (i <> f)) % (10 ^ T.length f))
    _ -> Nothing
  SList [SAtom "-", x] -> negate <$> constant x
  SList [SAtom "/", x, y] -> do
    a <- constant x
    b <- constant y
    guard (b /= 0)
    pure (a / b)
  _ -> Nothing
  where
    digits t = not (T.null t) && T.all isDigit t

wholeOf :: Rational -> Maybe Integer
wholeOf r = numerator r <$ guard (denominator r == 1)

int :: Integer -> SExp
int k
  | k < 0 = SList [SAtom "-", SAtom (T.pack (show (negate k)))]
  | otherwise = SAtom (T.pack (show k))
