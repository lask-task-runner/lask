{-# LANGUAGE OverloadedStrings #-}

-- | The patterns of @regex_test@ and @regex_full_test@ (spec 15.3) as
-- regular expressions of SMT-LIB, so that the prover knows which
-- strings a pattern matches (spec 4.7). A pattern is read as the
-- engine reads it ("Language.Lask.Builtins.Regex"): POSIX ERE, after
-- the @\\d@ @\\w@ @\\s@ escapes are rewritten, with @^@ and @$@ also
-- matching at the start and the end of a line, and with @.@ and a
-- negated bracket expression not matching a newline.
--
-- What is not read here exactly is not read at all: a pattern with an
-- anchor inside it, a named class other than @[:digit:]@ and
-- @[:xdigit:]@, or a backslash in a bracket expression gives Nothing,
-- and the prover knows of it only that it gives one answer of one
-- string.
module Language.Lask.Prover.Regex
  ( searchRegex,
    wholeRegex,
  )
where

import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Builtins.Regex (translate)
import Language.Lask.Prover.Smt (strLit)

-- | The language of the strings in which a pattern matches somewhere.
--
-- >>> searchRegex "^[a-z]+$"
-- Just "(re.++ (re.union (str.to_re \"\") (re.++ re.all (str.to_re \"\\u{a}\"))) (re.+ (re.range \"a\" \"z\")) (re.union (str.to_re \"\") (re.++ (str.to_re \"\\u{a}\") re.all)))"
-- >>> searchRegex "ab"
-- Just "(re.++ re.all (re.++ (str.to_re \"a\") (str.to_re \"b\")) re.all)"
-- >>> searchRegex "a^b"
-- Nothing
-- >>> searchRegex "[[:alpha:]]"
-- Nothing
searchRegex :: Text -> Maybe Text
searchRegex pat = union . map search <$> anchored pat
  where
    search (start, r, end) = concatRe [if start then lineStart else "re.all", r, if end then lineEnd else "re.all"]
    lineStart = "(re.union (str.to_re \"\") (re.++ re.all " <> newline <> "))"
    lineEnd = "(re.union (str.to_re \"\") (re.++ " <> newline <> " re.all))"

-- | The language of the strings a pattern matches the whole of. There
-- a @^@ that begins an alternative is at the start of the string and a
-- @$@ that ends one at its end, so both always match.
--
-- >>> wholeRegex "^[a-z]+$"
-- Just "(re.+ (re.range \"a\" \"z\"))"
-- >>> wholeRegex "ab|^c"
-- Just "(re.union (re.++ (str.to_re \"a\") (str.to_re \"b\")) (str.to_re \"c\"))"
-- >>> wholeRegex "a^b"
-- Nothing
wholeRegex :: Text -> Maybe Text
wholeRegex pat = union . map (\(_, r, _) -> r) <$> anchored pat

-- | The top-level alternatives of a pattern, each as whether a @^@
-- begins it, its body, and whether a @$@ ends it.
anchored :: Text -> Maybe [(Bool, Text, Bool)]
anchored pat = do
  ere <- either (const Nothing) Just (translate pat)
  branches <- topLevel (T.unpack ere)
  mapM branch branches
  where
    branch cs = do
      let (start, cs') = case cs of
            '^' : rest -> (True, rest)
            _ -> (False, cs)
          (end, body) = case reverse cs' of
            '$' : rest | not (escaped (reverse rest)) -> (True, reverse rest)
            _ -> (False, cs')
      r <- whole body
      pure (start, r, end)
    -- A trailing dollar is escaped when an odd number of backslashes
    -- comes before it.
    escaped rest = odd (length (takeWhile (== '\\') (reverse rest)))

newline :: Text
newline = "(str.to_re " <> strLit "\n" <> ")"

-- | The top-level alternatives of a pattern, split at the bars outside
-- groups and bracket expressions.
topLevel :: String -> Maybe [String]
topLevel = go (0 :: Int) ""
  where
    go depth acc cs = case cs of
      [] | depth == 0 -> Just [reverse acc]
      [] -> Nothing
      '\\' : c : rest -> go depth (c : '\\' : acc) rest
      '[' : rest -> do
        (inner, after) <- bracketSpan rest
        go depth (reverse ('[' : inner) <> acc) after
      '(' : rest -> go (depth + 1) ('(' : acc) rest
      ')' : rest -> go (depth - 1) (')' : acc) rest
      '|' : rest | depth == 0 -> (reverse acc :) <$> go 0 "" rest
      c : rest -> go depth (c : acc) rest

-- | The text of a bracket expression after its @[@, through its @]@,
-- and what follows it.
bracketSpan :: String -> Maybe (String, String)
bracketSpan cs =
  let (lead, rest) = case cs of
        '^' : ']' : r -> ("^]", r)
        '^' : r -> ("^", r)
        ']' : r -> ("]", r)
        r -> ("", r)
      go acc r = case r of
        [] -> Nothing
        '[' : ':' : r' -> let (name, r'') = breakOn ":]" r' in r'' >>= \after -> go (reverse ("[:" <> name <> ":]") <> acc) after
        ']' : r' -> Just (lead <> reverse acc <> "]", r')
        c : r' -> go (c : acc) r'
   in go "" rest
  where
    breakOn stop s = case s of
      [] -> ("", Nothing)
      _ | take (length stop) s == stop -> ("", Just (drop (length stop) s))
      c : s' -> let (a, b) = breakOn stop s' in (c : a, b)

-- | A pattern with no anchors as a regular expression.
whole :: String -> Maybe Text
whole cs = do
  (r, rest) <- alternation cs
  if null rest then Just r else Nothing

alternation :: String -> Maybe (Text, String)
alternation cs = do
  (r, rest) <- sequence' cs
  case rest of
    '|' : rest' -> do
      (r', rest'') <- alternation rest'
      Just (union [r, r'], rest'')
    _ -> Just (r, rest)

sequence' :: String -> Maybe (Text, String)
sequence' = go []
  where
    go acc cs = case cs of
      [] -> Just (concatRe (reverse acc), [])
      '|' : _ -> Just (concatRe (reverse acc), cs)
      ')' : _ -> Just (concatRe (reverse acc), cs)
      _ -> do
        (a, rest) <- atom cs
        (q, rest') <- quantified a rest
        go (q : acc) rest'

atom :: String -> Maybe (Text, String)
atom cs = case cs of
  '(' : rest -> do
    (r, rest') <- alternation rest
    case rest' of
      ')' : after -> Just (r, after)
      _ -> Nothing
  '[' : rest -> do
    (inner, after) <- bracketSpan rest
    r <- bracket (init inner)
    Just (r, after)
  '.' : rest -> Just ("(re.diff re.allchar " <> newline <> ")", rest)
  '\\' : c : rest -> Just (literal c, rest)
  '^' : _ -> Nothing
  '$' : _ -> Nothing
  '*' : _ -> Nothing
  '+' : _ -> Nothing
  '?' : _ -> Nothing
  c : rest -> Just (literal c, rest)
  [] -> Nothing

quantified :: Text -> String -> Maybe (Text, String)
quantified r cs = case cs of
  '*' : rest -> quantified ("(re.* " <> r <> ")") rest
  '+' : rest -> quantified ("(re.+ " <> r <> ")") rest
  '?' : rest -> quantified ("(re.opt " <> r <> ")") rest
  '{' : rest | Just (lo, hi, after) <- bound rest -> do
    q <- case hi of
      Just (Just h) | h >= lo -> Just (loop lo h)
      Just (Just _) -> Nothing
      Just Nothing -> Just (concatRe [loop lo lo, "(re.* " <> r <> ")"])
      Nothing -> Just (loop lo lo)
    quantified q after
  _ -> Just (r, cs)
  where
    loop lo hi = "((_ re.loop " <> T.pack (show lo) <> " " <> T.pack (show hi) <> ") " <> r <> ")"
    -- @{m}@, @{m,}@ or @{m,n}@; anything else after a brace leaves the
    -- brace a literal character, as the engine reads it.
    bound s = do
      let (m, s') = span isDigit s
      lo <- readNum m
      case s' of
        '}' : after -> Just (lo, Nothing, after)
        ',' : '}' : after -> Just (lo, Just Nothing, after)
        ',' : s'' -> do
          let (n, s''') = span isDigit s''
          hi <- readNum n
          case s''' of
            '}' : after -> Just (lo, Just (Just hi), after)
            _ -> Nothing
        _ -> Nothing
    readNum :: String -> Maybe Int
    readNum d
      | null d || length d > 4 = Nothing
      | otherwise = Just (read d)

-- | The body of a bracket expression, its brackets taken off.
bracket :: String -> Maybe Text
bracket cs = case cs of
  '^' : rest -> do
    items <- members rest
    Just ("(re.diff re.allchar " <> union (newline : items) <> ")")
  _ -> union <$> members cs
  where
    members s = case s of
      [] -> Just []
      '\\' : _ -> Nothing
      '[' : ':' : rest -> do
        let (name, after) = break (== ':') rest
        case after of
          ':' : ']' : rest' -> (:) <$> named name <*> members rest'
          _ -> Nothing
      '[' : '=' : _ -> Nothing
      '[' : '.' : _ -> Nothing
      a : '-' : b : rest | b /= ']' -> if a <= b then (range a b :) <$> members rest else Nothing
      c : rest -> (literal c :) <$> members rest
    named name = case name of
      "digit" -> Just (range '0' '9')
      "xdigit" -> Just (union [range '0' '9', range 'a' 'f', range 'A' 'F'])
      _ -> Nothing
    range a b = "(re.range " <> strLit (T.singleton a) <> " " <> strLit (T.singleton b) <> ")"

literal :: Char -> Text
literal c = "(str.to_re " <> strLit (T.singleton c) <> ")"

union :: [Text] -> Text
union rs = case rs of
  [] -> "re.none"
  [r] -> r
  _ -> "(re.union " <> T.unwords rs <> ")"

concatRe :: [Text] -> Text
concatRe rs = case rs of
  [] -> "(str.to_re \"\")"
  [r] -> r
  _ -> "(re.++ " <> T.unwords rs <> ")"
