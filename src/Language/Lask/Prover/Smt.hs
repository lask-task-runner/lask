{-# LANGUAGE OverloadedStrings #-}

-- | SMT-LIB 2 as the prover writes and reads it (spec 4.7): numbers and
-- strings of the program as terms, and the values of a model, which Z3
-- gives in SMT-LIB, as the program would write them. Nothing here calls
-- Z3 ("Language.Lask.Prover.Z3").
module Language.Lask.Prover.Smt
  ( realLit,
    strLit,
    values,
    renderValue,
    shownNumber,
    rationalValue,
    decimalValue,
    simpler,
    briefNumber,
    SExp (..),
    sexps,
    renderSExp,
    smtString,
    conjuncts,
  )
where

import Data.List (sortOn)
import Data.Ratio (denominator, numerator)
import Data.Scientific (Scientific, base10Exponent, coefficient, fromRationalRepetend, normalize, scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Runtime.Value (formatNumber, quoteString)
import Numeric (readHex, showHex)

-- | A decimal as a real.
--
-- >>> realLit 1.5
-- "(/ 15.0 10.0)"
-- >>> realLit (-2)
-- "(- 2.0)"
realLit :: Scientific -> Text
realLit n
  | n < 0 = "(- " <> realLit (negate n) <> ")"
  | e >= 0 = T.pack (show (c * 10 ^ e)) <> ".0"
  | otherwise = "(/ " <> T.pack (show c) <> ".0 " <> T.pack (show (10 ^ negate e :: Integer)) <> ".0)"
  where
    c = coefficient n
    e = base10Exponent n


-- | A string as SMT-LIB writes one: quotes doubled, and everything
-- outside printable ASCII, the backslash included, as @\\u{...}@.
--
-- >>> strLit "a\"é\\"
-- "\"a\"\"\\u{e9}\\u{5c}\""
strLit :: Text -> Text
strLit s = "\"" <> T.concatMap one s <> "\""
  where
    one ch
      | ch == '"' = "\"\""
      | ch == '\\' || ch < ' ' || ch > '~' = "\\u{" <> T.pack (showHex (fromEnum ch) "") <> "}"
      | otherwise = T.singleton ch


-- | The values of the output of @(get-value ...)@, each as Z3 writes
-- it: @((x 1.0) (y (- 2.0)))@ gives @1.0@ and @(- 2.0)@.
--
-- >>> values "((x 1.0)\n (y (- 2.0)) (s \"a b\"))"
-- ["1.0","(- 2.0)","\"a b\""]
values :: Text -> [Text]
values t = case sexps (T.strip t) of
  [SList pairs] -> [renderSExp v | SList [_, v] <- pairs]
  _ -> []

data SExp = SAtom Text | SList [SExp]
  deriving (Eq, Show)

renderSExp :: SExp -> Text
renderSExp (SAtom a) = a
renderSExp (SList xs) = "(" <> T.unwords (map renderSExp xs) <> ")"

-- | The s-expressions of a text, strings and @|quoted|@ symbols kept
-- whole.
sexps :: Text -> [SExp]
sexps = fst . many'
  where
    many' t = case T.uncons (T.stripStart t) of
      Nothing -> ([], "")
      Just (')', _) -> ([], T.stripStart t)
      _ -> let (x, rest) = one (T.stripStart t); (xs, rest') = many' rest in (x : xs, rest')
    one t = case T.uncons t of
      Just ('(', rest) ->
        let (xs, rest') = many' rest
         in (SList xs, T.drop 1 rest')
      Just ('"', rest) -> let (s, rest') = str rest in (SAtom ("\"" <> s <> "\""), rest')
      Just ('|', rest) -> let (s, rest') = T.breakOn "|" rest in (SAtom ("|" <> s <> "|"), T.drop 1 rest')
      _ -> let (a, rest) = T.break (\c -> c == '(' || c == ')' || c == ' ' || c == '\n' || c == '\t') t in (SAtom a, rest)
    -- A string ends at a quote that is not doubled.
    str t = case T.breakOn "\"" t of
      (pre, post)
        | "\"\"" `T.isPrefixOf` post -> let (s, rest) = str (T.drop 2 post) in (pre <> "\"\"" <> s, rest)
        | otherwise -> (pre, T.drop 1 post)

-- | The terms a conjunction is made of, nested ones flattened: a term
-- that is not one is its only conjunct.
--
-- >>> conjuncts "(and (> x 0.0) (and (str.prefixof \"a b\" s) p))"
-- ["(> x 0.0)","(str.prefixof \"a b\" s)","p"]
-- >>> conjuncts "(and (=> g (and p q)) (=> (not g) r))"
-- ["(=> g p)","(=> g q)","(=> (not g) r)"]
-- >>> conjuncts "(or p q)"
-- ["(or p q)"]
conjuncts :: Text -> [Text]
conjuncts t = case sexps t of
  [SList (SAtom "and" : xs)] -> concatMap (conjuncts . renderSExp) xs
  -- What holds of a way of reaching it holds part by part.
  [SList [SAtom "=>", g, x]] -> ["(=> " <> renderSExp g <> " " <> c <> ")" | c <- conjuncts (renderSExp x)]
  _ -> [t]

-- | A value of a model as the program would write it: a number, a
-- string, a boolean. Nothing for one that is not written as any, as an
-- algebraic number is.
--
-- >>> renderValue "(- (/ 1.0 2.0))"
-- Just "-0.5"
-- >>> renderValue "\"a\"\"\\u{e9}\\u{0}\""
-- Just "\"a\\\"\233\\u{0}\""
-- >>> renderValue "(/ 1.0 3.0)"
-- Just "0.3333333333333333"
renderValue :: Text -> Maybe Text
renderValue t = case T.unpack t of
  "true" -> Just "true"
  "false" -> Just "false"
  '"' : _ -> quoteString . T.pack <$> smtString (T.drop 1 (T.dropEnd 1 t))
  _ -> number <$> rationalValue t
  where
    -- A number that does not end is cut to 16 significant digits.
    number :: Rational -> Text
    number r
      | Just n <- decimalOf r = shownNumber n
      | otherwise =
          let a = abs r
              d0 = digits (numerator a) - digits (denominator a)
              d = if a < 10 ^^ d0 then d0 - 1 else d0
              m = round (a * 10 ^^ (15 - d)) :: Integer
           in shownNumber (scientific (if r < 0 then negate m else m) (d - 15))
    digits :: Integer -> Int
    digits = length . show

-- | A number of a model as the decimal it is, when it ends: Nothing
-- for one that repeats, whose repetend, of a denominator of hundreds of
-- digits as Z3 gives of the exact range of a Number, would take far too
-- long to find.
--
-- >>> decimalValue "(- (/ 1.0 4.0))"
-- Just (-0.25)
-- >>> decimalValue "(/ 1.0 3.0)"
-- Nothing
-- >>> decimalValue "(/ 1.0 170141183460469231731687303715884105727.0)"
-- Nothing
decimalValue :: Text -> Maybe Scientific
decimalValue t = decimalOf =<< rationalValue t

-- | A rational as the decimal it is, when it ends.
decimalOf :: Rational -> Maybe Scientific
decimalOf r
  | terminates (denominator r) = either (const Nothing) (Just . fst) (fromRationalRepetend Nothing r)
  | otherwise = Nothing
  where
    terminates n
      | n `mod` 2 == 0 = terminates (n `div` 2)
      | n `mod` 5 == 0 = terminates (n `div` 5)
      | otherwise = n == 1

-- | A number of a model as a rational: Z3 writes reals as decimals,
-- negations and quotients of them. Nothing for anything else.
--
-- >>> rationalValue "(- (/ 1.0 4.0))"
-- Just ((-1) % 4)
-- >>> rationalValue "true"
-- Nothing
rationalValue :: Text -> Maybe Rational
rationalValue t = rational (T.words (T.filter (\ch -> ch /= '(' && ch /= ')') t))
  where
    rational ws = case ws of
      ["-", rest] -> negate <$> rational [rest]
      "-" : rest -> negate <$> rational rest
      ["/", a, b] | Just d <- decimal b, d /= 0 -> (/ d) <$> decimal a
      [a] -> decimal a
      _ -> Nothing
    decimal :: Text -> Maybe Rational
    decimal a = case T.splitOn "." a of
      [i] | T.all (`elem` ['0' .. '9']) i, not (T.null i) -> Just (fromInteger (read (T.unpack i)))
      [i, f]
        | T.all (`elem` ['0' .. '9']) (i <> f), not (T.null i) ->
            Just (fromInteger (read (T.unpack (i <> f))) / fromInteger (10 ^ T.length f))
      _ -> Nothing

-- | Shorter numbers to show in place of one a model gives, simplest
-- first: 0, then the number cut to no decimal place, then to one, and
-- so on to six, each rounded and then towards either side, then the
-- number cut to one, two and three significant digits, which is what
-- shortens one very large or very small; those of fewer significant
-- digits first, so that a number of hundreds of digits is not cut to
-- a whole one of hundreds still. None when the number is short
-- already: no more than two decimal places, and less than a million.
--
-- >>> map shownNumber (simpler (4999 / 10000 - 1 / 10 ^ 30))
-- ["0","1","0.5","0.4","0.49","0.499","0.4999","0.4998","0.49989","0.499899"]
-- >>> map shownNumber (simpler (22227587 / 10 ^ 169))
-- ["0","1","0.1","0.01","0.001","0.0001","0.00001","0.000001","2e-162","2.2e-162","2.22e-162"]
-- >>> simpler 1.5
-- []
-- >>> map shownNumber (simpler (2 / 10 ^ 162))
-- ["0","1","0.1","0.01","0.001","0.0001","0.00001","0.000001"]
-- >>> take 3 (map shownNumber (simpler (89884656743115785 * 10 ^ 291 + 1 / 100)))
-- ["0","9e307","8.99e307"]
simpler :: Rational -> [Scientific]
simpler r
  | short = []
  | otherwise = sortOn digits (map fromRational (filter (/= r) (unique (0 : concat [[cut round k, cut floor k, cut ceiling k] | k <- [0 .. 6 :: Int]] <> [significant k | r /= 0, k <- [1 .. 3]]))))
  where
    short = abs r < 1000000 && denominator (r * 100) == 1
    cut f k = fromInteger (f (r * 10 ^ k)) / 10 ^ k
    -- Rounded to k significant digits.
    significant k =
      let e = magnitude (abs r) - k + 1
       in fromInteger (round (r / 10 ^^ e)) * 10 ^^ e
    -- The exponent of the leading digit.
    magnitude a = length (takeWhile (<= a) [10 ^^ n | n <- [lo ..]]) + lo - 1
      where
        lo = negate (length (show (denominator a))) - 1
    unique = foldr (\x xs -> x : filter (/= x) xs) []
    digits n = length (show (abs (coefficient (normalize n))))

-- | A number shown in a message: whole when it has few digits, and
-- otherwise cut in the middle, with the count of its digits, since no
-- one reads hundreds of them.
--
-- >>> briefNumber "1.5"
-- "1.5"
-- >>> briefNumber (T.pack ("1." <> replicate 300 '0' <> "25"))
-- "1.0000000000\8230\&000025 (303 digits)"
briefNumber :: Text -> Text
briefNumber t
  | n <= 40 = t
  | otherwise = T.take 12 t <> "\8230" <> T.takeEnd 6 t <> " (" <> T.pack (show n) <> " digits)"
  where
    n = T.length (T.filter (`elem` ['0' .. '9']) t)

-- | A number as a message shows it: as the program writes it, and with
-- an exponent when it is very large or very small.
--
-- >>> shownNumber 1.5
-- "1.5"
-- >>> shownNumber (scientific 5 (-324))
-- "5e-324"
-- >>> shownNumber (scientific (-125) 30)
-- "-1.25e32"
shownNumber :: Scientific -> Text
shownNumber n
  | n == 0 || (abs n >= 1e-6 && abs n < 1e21) = formatNumber n
  | otherwise =
      let n' = normalize n
          ds = show (abs (coefficient n'))
          e = base10Exponent n' + length ds - 1
          mantissa = case ds of
            [d] -> [d]
            d : rest -> d : '.' : rest
            [] -> "0"
       in (if n < 0 then "-" else "") <> T.pack mantissa <> "e" <> T.pack (show e)

-- | The characters of an SMT-LIB string, its quotes taken off.
smtString :: Text -> Maybe String
smtString s = case T.uncons s of
  Nothing -> Just []
  Just ('"', rest) | Just ('"', rest') <- T.uncons rest -> ('"' :) <$> smtString rest'
  Just ('\\', rest)
    | Just hexes <- T.stripPrefix "u{" rest,
      (h, rest') <- T.breakOn "}" hexes,
      [(n, "")] <- readHex (T.unpack h) ->
        (toEnum n :) <$> smtString (T.drop 1 rest')
  Just (ch, rest) -> (ch :) <$> smtString rest
