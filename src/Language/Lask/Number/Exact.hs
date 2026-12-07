-- | The operations on @Number@ whose exact result need not be a decimal
-- that ends (spec 6.2, 15.2): each is exact when it is one, and is
-- otherwise rounded to 'significantDigits' significant digits, half to
-- even, as an IEEE 754 decimal128 holds a number. None checks the range
-- of Number (4.1); the caller does, as it does of @+@.
module Language.Lask.Number.Exact
  ( significantDigits,
    quotient,
    squareRoot,
    power,
    roundHalfEven,
  )
where

import Data.Ratio (denominator, numerator, (%))
import Data.Scientific (Scientific, coefficient, isInteger, normalize, scientific)

-- $setup
-- >>> import Data.Scientific (Scientific)

-- | The significant digits of a result whose decimal does not end.
significantDigits :: Int
significantDigits = 34

-- | The quotient of a nonzero divisor: exact when its decimal ends, as
-- it always does of a divisor such as 2, 8, 10 or 0.25.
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
quotient a b = decimal (toRational a / toRational b)

-- | The square root of a number not below 0: exact when it is a decimal
-- that ends, as of a square, and otherwise the root itself rounded.
--
-- >>> squareRoot 16
-- 4.0
-- >>> squareRoot 0.0625
-- 0.25
-- >>> squareRoot 2
-- 1.414213562373095048801688724209698
-- >>> squareRoot 100000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
-- 1.0e150
squareRoot :: Scientific -> Scientific
squareRoot a
  | a == 0 = 0
  | Just n <- exactRoot (numerator r), Just d <- exactRoot (denominator r), Just s <- ending (n % d) = s
  | otherwise = scientific (rounded (scaled * 4)) shift
  where
    r = toRational a
    -- The root lies in [10^e, 10^(e + 1)), and is wanted to the digit
    -- of 10^shift: the nearest whole number to the root of r scaled
    -- by 10^(-2 shift). The root is not a decimal that ends, so it is
    -- never halfway, and the floor of twice it decides.
    e = leading r `div` 2
    shift = e - significantDigits + 1
    scaled = r * 10 ^^ negate (2 * shift)
    rounded x = (integerRoot (floor x) + 1) `div` 2
    exactRoot n = let s = integerRoot n in if s * s == n then Just s else Nothing

-- | @base@ raised to @exponent@, or why it is not a real number. Of a
-- whole exponent it is exact, as repeated multiplication would give
-- it, unless its digits would run to many thousands; of any other, or
-- of those, it is rounded, exact when it has no more digits than that.
-- A result far beyond the range of Number is given as some number
-- beyond it, without being computed.
--
-- >>> power 2 10
-- Right 1024.0
-- >>> power 2 (-1)
-- Right 0.5
-- >>> power 1.1 30
-- Right 17.449402268886407318558803753801
-- >>> power 4 0.5
-- Right 2.0
-- >>> power 2 0.5
-- Right 1.414213562373095048801688724209698
-- >>> power 10 0.3
-- Right 1.995262314968879601352455396739536
-- >>> power (-8) 0.5
-- Left "pow is not a real number for these arguments"
power :: Scientific -> Scientific -> Either String Scientific
power a b
  | b == 0 = Right 1
  | a == 0 = if b > 0 then Right 0 else Left "pow of 0 to a negative exponent is not a real number"
  | a == 1 = Right 1
  | isInteger b = Right (whole (truncate b))
  | a < 0 = Left "pow is not a real number for these arguments"
  | b == 0.5 = Right (squareRoot a)
  | otherwise = Right (transcendental (toRational a) (toRational b))
  where
    whole :: Integer -> Scientific
    whole n
      -- |a^n| lies in [10^(l n), 10^((l + 1) n)) for n > 0, and the
      -- other way round for n < 0.
      | low > 400 = beyond
      | high < -400 = 0
      | coefficientDigits * abs n > 20000 = transcendental (toRational a) (fromInteger n)
      | n > 0 = a ^ n
      | otherwise = quotient 1 (a ^ negate n)
      where
        l = toInteger (leading (toRational (abs a)))
        (low, high) = if n > 0 then (l * n, (l + 1) * n) else ((l + 1) * n, l * n)
        coefficientDigits = toInteger (length (show (abs (coefficient (normalize a)))))
        beyond = (if a < 0 && odd n then negate else id) (scientific 1 1000)

-- | @a^b@ of a positive @a@, as @exp(b ln a)@, worked in fixed point to
-- enough digits that the rounding to 'significantDigits' is of the
-- true value: what is wrong of the work is far below the last digit.
transcendental :: Rational -> Rational -> Scientific
transcendental a b
  | y > 800 = scientific 1 1000
  | y < -800 = 0
  -- Worked in fixed point, the value is a decimal that ends whatever
  -- the true one is: it is rounded always.
  | otherwise = significant (expFixed p yFixed / fromInteger scale)
  where
    -- An estimate of b ln a, for the range and for the digits needed.
    y = fromRational b * approxLn a :: Double
    -- The digits worked to: those kept, those lost to the terms of the
    -- series, and those b and the exponent of a multiply the error by.
    p = significantDigits + 30 + digitsOf (abs (truncate (fromRational b :: Double) :: Integer)) + digitsOf (toInteger (abs (leading a)))
    scale = 10 ^ p :: Integer
    yFixed = round (b * fromInteger (lnFixed p a))
    digitsOf n = length (show n)
    -- x = m 2^k with m in [1, 2): m and k are each a Double.
    approxLn x = let k = log2Floor x in fromIntegral k * log 2 + log (fromRational (x / 2 ^^ k))

-- | @ln x@ of a positive rational, as a whole number scaled by 10^p:
-- @x = m 2^k@ with @m@ in [1, 2), and @ln m = 2 atanh((m - 1)/(m + 1))@.
lnFixed :: Int -> Rational -> Integer
lnFixed p x = k * ln2 + atanh2 ((m - 1) / (m + 1))
  where
    k = toInteger (log2Floor x)
    m = x / 2 ^^ k
    ln2 = atanh2 (1 % 3 :: Rational)
    scale = 10 ^ p :: Integer
    -- 2 atanh z for 0 <= z < 1/3, by its series z + z^3/3 + z^5/5 ...
    atanh2 z = 2 * go (round (z * fromInteger scale)) 1 0
      where
        z2 = round (z * z * fromInteger scale) :: Integer
        go term j acc
          | term == 0 = acc
          | otherwise = go (term * z2 `div` scale) (j + 2) (acc + term `div` j)

-- | @exp y@ for @y@ scaled by 10^p, as a whole number scaled by 10^p,
-- and kept as a rational: @y = n ln 2 + t@ with |t| at most about 0.35,
-- @exp t@ by its series, and the power of two exactly.
expFixed :: Int -> Integer -> Rational
expFixed p y = fromInteger (series t 1 scale scale) * 2 ^^ n
  where
    scale = 10 ^ p :: Integer
    ln2 = lnFixed p 2
    n = (2 * y + ln2) `div` (2 * ln2)
    t = y - n * ln2
    series x k term acc
      | term == 0 = acc
      | otherwise =
          let term' = term * x `quot` (scale * k)
           in series x (k + 1) term' (acc + term')

-- | A number rounded to the nearest whole number, a half to the even one.
--
-- >>> roundHalfEven 2.5
-- 2
-- >>> roundHalfEven 3.5
-- 4
-- >>> roundHalfEven 2.5000000000000001
-- 3
roundHalfEven :: Scientific -> Integer
roundHalfEven = round . toRational

-- | A rational as a decimal: itself when its decimal ends, and
-- otherwise rounded to 'significantDigits' significant digits.
decimal :: Rational -> Scientific
decimal r = maybe (significant r) id (ending r)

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
    factor :: Integer -> Integer -> (Int, Integer)
    factor q n
      | n `mod` q == 0 = let (c, m) = factor q (n `div` q) in (c + 1, m)
      | otherwise = (0, n)

-- | A nonzero rational rounded to 'significantDigits' significant
-- digits, half to even.
significant :: Rational -> Scientific
significant r = scientific (round (r / 10 ^^ shift)) shift
  where
    shift = leading (abs r) - significantDigits + 1

-- | The exponent of the leading digit of a positive rational.
leading :: Rational -> Int
leading x = settle (length (show (numerator x)) - length (show (denominator x)))
  where
    settle e
      | 10 ^^ e > x = settle (e - 1)
      | 10 ^^ (e + 1) <= x = settle (e + 1)
      | otherwise = e

-- | The exponent of the leading binary digit of a positive rational.
log2Floor :: Rational -> Int
log2Floor x = settle (bits (numerator x) - bits (denominator x))
  where
    bits :: Integer -> Int
    bits n = length (takeWhile (> 0) (iterate (`div` 2) n))
    settle e
      | 2 ^^ e > x = settle (e - 1)
      | 2 ^^ (e + 1) <= x = settle (e + 1)
      | otherwise = e

-- | The floor of the square root of a whole number not below 0.
integerRoot :: Integer -> Integer
integerRoot n
  | n < 2 = n
  | otherwise = go (2 ^ ((bits n + 1) `div` 2))
  where
    bits :: Integer -> Int
    bits m = length (takeWhile (> 0) (iterate (`div` 2) m))
    go x =
      let x' = (x + n `div` x) `div` 2
       in if x' >= x then x else go x'
