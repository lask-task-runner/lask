{-# LANGUAGE OverloadedStrings #-}

-- | That a string joined from parts begins with, ends with or contains a
-- literal, stated part by part (spec 4.7).
--
-- Z3 gives up on such a question of a joined string,
-- @(str.suffixof "/.." (str.++ "x/" s))@ beside what is known of @s@,
-- however long it is given: it does not split it by the length of @s@.
-- Split here, it is a question of each part, which Z3 decides at once:
-- a literal is short, so there are few ways it can lie across the parts.
-- Each part that is not a literal is asked as a language, as a literal
-- needle of @contains@ is, which Z3 reasons with alongside the patterns
-- the part is known to match.
--
-- Nothing here calls Z3 ("Language.Lask.Prover.Z3").
module Language.Lask.Prover.Affix
  ( Part (..),
    parts,
    endsWith,
    startsWith,
    containsLit,
  )
where

import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Prover.Smt (SExp (..), renderSExp, sexps, smtString, strLit)

-- | A part of a joined string: a literal, or a term of which only its
-- sort is known here.
data Part = Lit String | Term Text
  deriving (Eq, Show)

-- | The parts of a string term, nested joins flattened.
--
-- >>> parts "(str.++ \"x/\" (str.++ s \"\"\"\") t)"
-- [Lit "x/",Term "s",Lit "\"",Term "t"]
-- >>> parts "s"
-- [Term "s"]
parts :: Text -> [Part]
parts t = case sexps t of
  [e] -> go e
  _ -> [Term t]
  where
    go e = case e of
      SList (SAtom "str.++" : es) -> concatMap go es
      SAtom a | Just s <- literal a -> [Lit s]
      _ -> [Term (renderSExp e)]
    literal a = case T.stripPrefix "\"" a >>= T.stripSuffix "\"" of
      Just body -> smtString body
      Nothing -> Nothing

-- | That the parts joined end with the literal.
--
-- >>> endsWith "/.." [Lit "x/", Term "s"]
-- "(or (str.in_re s (re.++ re.all (str.to_re \"/..\"))) (= s \"..\"))"
-- >>> endsWith "ab" [Term "s", Lit "b"]
-- "(str.in_re s (re.++ re.all (str.to_re \"a\")))"
-- >>> endsWith "ab" [Lit "x", Lit "ab"]
-- "true"
endsWith :: String -> [Part] -> Text
endsWith needle ps = case reverse ps of
  _ | null needle -> "true"
  [] -> "false"
  Lit s : before
    | length s >= length needle -> bool (needle `isSuffixOf` s)
    | s `isSuffixOf` needle -> endsWith (dropEnd (length s) needle) (reverse before)
    | otherwise -> "false"
  Term t : before ->
    disj
      ( inRe t ("(re.++ re.all " <> toRe needle <> ")")
          : [ conj ["(= " <> t <> " " <> strLit (T.pack tailPart) <> ")", endsWith headPart (reverse before)]
            | j <- [0 .. length needle - 1],
              let (headPart, tailPart) = splitAt (length needle - j) needle
            ]
      )

-- | That the parts joined begin with the literal.
--
-- >>> startsWith "-" [Term "s", Lit "x"]
-- "(str.in_re s (re.++ (str.to_re \"-\") re.all))"
-- >>> startsWith "ab" [Lit "a", Term "s"]
-- "(str.in_re s (re.++ (str.to_re \"b\") re.all))"
startsWith :: String -> [Part] -> Text
startsWith needle ps = case ps of
  _ | null needle -> "true"
  [] -> "false"
  Lit s : after
    | length s >= length needle -> bool (needle `isPrefixOf` s)
    | s `isPrefixOf` needle -> startsWith (drop (length s) needle) after
    | otherwise -> "false"
  Term t : after ->
    disj
      ( inRe t ("(re.++ " <> toRe needle <> " re.all)")
          : [ conj ["(= " <> t <> " " <> strLit (T.pack headPart) <> ")", startsWith tailPart after]
            | j <- [0 .. length needle - 1],
              let (headPart, tailPart) = splitAt j needle
            ]
      )

-- | That the parts joined contain the literal: in one part, or across
-- the end of one and what follows it.
--
-- >>> containsLit "ab" [Lit "xa", Term "s"]
-- "(or (str.in_re s (re.++ re.all (str.to_re \"ab\") re.all)) (str.in_re s (re.++ (str.to_re \"b\") re.all)))"
-- >>> containsLit "ab" [Lit "xa", Lit "by"]
-- "true"
containsLit :: String -> [Part] -> Text
containsLit needle ps = case ps of
  _ | null needle -> "true"
  [] -> "false"
  [p] -> within p
  p : after ->
    disj
      ( within p
          : containsLit needle after
          : [ conj [endsWith (take i needle) [p], startsWith (drop i needle) after]
            | i <- [1 .. length needle - 1]
            ]
      )
  where
    within p = case p of
      Lit s -> bool (needle `isInfixOf` s)
      Term t -> inRe t ("(re.++ re.all " <> toRe needle <> " re.all)")

inRe :: Text -> Text -> Text
inRe t re = "(str.in_re " <> t <> " " <> re <> ")"

toRe :: String -> Text
toRe s = "(str.to_re " <> strLit (T.pack s) <> ")"

bool :: Bool -> Text
bool b = if b then "true" else "false"

dropEnd :: Int -> [a] -> [a]
dropEnd n xs = take (length xs - n) xs

-- | A disjunction, what is false left out, and true when one is.
disj :: [Text] -> Text
disj ts
  | "true" `elem` ts = "true"
  | otherwise = case filter (/= "false") ts of
      [] -> "false"
      [t] -> t
      ts' -> "(or " <> T.unwords ts' <> ")"

-- | A conjunction, what is true left out, and false when one is.
conj :: [Text] -> Text
conj ts
  | "false" `elem` ts = "false"
  | otherwise = case filter (/= "true") ts of
      [] -> "true"
      [t] -> t
      ts' -> "(and " <> T.unwords ts' <> ")"
