{-# LANGUAGE OverloadedStrings #-}

-- | A literal begun with, ended with or contained by a joined string,
-- stated part by part, against the strings themselves: Z3 finds the
-- statement true of the parts exactly when the joined string has the
-- literal there.
module Language.Lask.Prover.AffixSpec (spec) where

import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Text as T
import Language.Lask.Prover.Affix (Part (..), containsLit, endsWith, startsWith)
import Language.Lask.Prover.Smt (strLit)
import Language.Lask.Prover.Z3 (Answer (..), solve)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = describe "Language.Lask.Prover.Affix" $ do
  it "ends with a literal exactly when the joined string does" $
    agrees endsWith isSuffixOf
  it "begins with a literal exactly when the joined string does" $
    agrees startsWith isPrefixOf
  it "contains a literal exactly when the joined string does" $
    agrees containsLit isInfixOf

-- | Each part is a literal or a term pinned to its string; the
-- statement is asked to be true, and false, of the pins.
agrees :: (String -> [Part] -> T.Text) -> (String -> String -> Bool) -> Property
agrees f holds =
  withMaxSuccess 300 . forAll needles $ \needle -> forAll pieces $ \ps ->
    let terms = ["|p" <> T.pack (show i) <> "|" | i <- [0 .. length ps - 1 :: Int]]
        asParts = [if lit then Lit s else Term t | ((lit, s), t) <- zip ps terms]
        script = T.unlines $
          ["(declare-fun " <> t <> " () String)" | t <- terms]
            <> ["(assert (= " <> t <> " " <> strLit (T.pack s) <> "))" | ((_, s), t) <- zip ps terms]
        expected = needle `holds` concatMap snd ps
        statement = f needle asParts
        answer b = solve (script <> "(assert " <> (if b then statement else "(not " <> statement <> ")") <> ")") []
     in counterexample (T.unpack statement) $
          (isSat (answer True), isSat (answer False)) === (expected, not expected)
  where
    isSat a = case a of
      Sat _ -> True
      _ -> False
    -- Few letters, so that a needle and the parts often overlap.
    alphabet = elements "a/."
    needles = choose (0, 4) >>= (`vectorOf` alphabet)
    pieces = choose (0, 4) >>= (`vectorOf` ((,) <$> arbitrary <*> (choose (0, 3) >>= (`vectorOf` alphabet))))
