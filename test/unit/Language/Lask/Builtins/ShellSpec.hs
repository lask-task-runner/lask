{-# LANGUAGE OverloadedStrings #-}

module Language.Lask.Builtins.ShellSpec (spec) where

import Data.Foldable (for_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (for)
import Language.Lask.Builtins.Shell
import Language.Lask.Builtins.ShellHoles
import System.Environment (lookupEnv)
import System.Process (readProcess, readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxDiscardRatio, modifyMaxSuccess, prop)
import Test.QuickCheck hiding (Discard)
import Test.QuickCheck.Property (Discard (..))

-- | What @sh@ prints for @printf %s <word>@.
viaShell :: Text -> IO Text
viaShell word = T.pack <$> readProcess "sh" ["-c", "printf %s " <> T.unpack word] ""

-- | Values with every character the shell treats specially.
nasty :: [Text]
nasty =
  [ "",
    "plain",
    "a b",
    "it's",
    "say \"hi\"",
    "$HOME $(echo pwned) `echo pwned`",
    "back\\slash\\",
    "semi; rm -rf / && echo | cat > x",
    "*?[a]~#!{a,b}",
    "line\nbreak\ttab",
    "'\"'\"\\'"
  ]

-- | A command string with a hole at each @\@@.
holes :: String -> [Atom]
holes = go 0
  where
    go _ [] = []
    go n ('@' : cs) = Hole n : go (n + 1) cs
    go n (c : cs) = Lit c : go n cs

-- | The command a string with holes runs as when each has this value,
-- or why it does not run.
filled :: String -> Text -> Either Text Text
filled template v = T.concat <$> mapM part atoms
  where
    atoms = holes template
    places = holePlaces atoms :: Map Int Place
    part a = case a of
      Lit c -> Right (T.singleton c)
      Raw -> Right ""
      Hole i -> case Map.lookup i places of
        Just (Place q back) -> Right ((if back then shellEscape InBackquotes else id) (shellEscape (quoting q) v))
        Just (Refused why) -> Left why
        Nothing -> Left "not placed"
    quoting q = case q of
      Unquoted -> QuoteNone
      InSingle -> QuoteSingle
      InDouble -> QuoteDouble
      Reopened -> QuoteReopened

-- | Commands that print the value of their one hole, alone.
printing :: [String]
printing =
  [ "printf %s @",
    "printf %s \"@\"",
    "printf %s '@'",
    "printf %s \"$(printf %s @)\"",
    "printf %s \"$NOPE_X@\"",
    "printf %s \"$(printf %s \"@\")\"",
    "printf %s \"$(printf %s '@')\"",
    "printf %s \"$(printf %s \"$(printf %s \"@\")\")\"",
    "printf %s \"`printf %s @`\"",
    "printf %s \"`printf %s '@'`\"",
    "printf %s \"`printf %s \\\"@\\\"`\"",
    "printf %s \"$(printf %s `printf %s ok >/dev/null` @)\"",
    "true | # it's a comment\nprintf %s @",
    "true $'it is' && printf %s @",
    "cat <<EOF >/dev/null && printf %s @\nit's (\nEOF",
    "cat <<'E F' >/dev/null\nit's\nE F\nprintf %s \"@\"",
    "true \"${HOME:-\"it's\"}\" ${HOME:-'\"'}; printf %s @",
    "true $((1 + (2))) && printf %s '@'",
    "case a in a) printf %s @;; esac",
    "( (printf %s @) )"
  ]

-- | Commands with a hole no escaping makes safe.
refused :: [String]
refused =
  [ "echo a # @",
    "cat <<EOF\n@\nEOF",
    "cat <<'EOF'\nhello @\nEOF",
    "echo $((1 + @))",
    "echo \"$((1 + @))\"",
    "echo $[1 + @]",
    "echo \"${X:-@}\"",
    "echo ${X:-\"$(echo @)\"}",
    "echo $'@'",
    "echo $'it\\'s' @",
    "echo $@",
    "echo \\@",
    "echo \"\\@\"",
    "echo `echo \\`echo @\\``",
    "echo $(case a in a) echo;; esac; echo @)",
    "echo $(echo # it's\necho @)",
    "echo $(cat <<EOF\n)'\nEOF\n) @"
  ]

-- | A value that prints @INJ@ wherever a shell runs any part of it.
hostile :: Gen Text
hostile = T.concat <$> listOf1 (elements (["'", "\"", "\\", "`", "$", "(", ")", "}", "#", " ", "\n", "EOF", "\nEOF\n", "a", ";", "\\'", "''", "]", "a["] <> replicate 5 payload <> ["$(" <> body <> ")", "`" <> body <> "`"]))
  where
    body = "printf 'I%sJ' N >&2"
    payload = ";" <> body <> ";"

-- | Command strings built with no regard to whether they make sense.
template :: Gen String
template = concat <$> listOf1 (frequency [(2, pure "@"), (5, elements fragments)])
  where
    fragments =
      ["echo ", " ", "\n", ";", "|", "&&", "(", ")", "$(", "`", "\\`", "\"", "'", "\\", "\\\"", "$", "$'", "${", "}", "$((", "))", "$[", "]", "#", " # ", "x", "a", "${x:-", "${x#", "<<EOF", "<<'EOF'", "<<-EOF", "\nEOF\n", "EOF", "case x in ", "x) ", ";;", " esac ", "it's", "\\\n", "$x", "\"$(", ")\"", "`\""]

spec :: Spec
spec = describe "Language.Lask.Builtins.Shell (spec 6.6, 15.5)" $ do
  it "quotes a value outside quotes as one word that expands to it" $
    mapM_ (\v -> viaShell (shellEscape QuoteNone v) `shouldReturn` v) nasty
  it "escapes a value inside single quotes so that they expand to it" $
    mapM_ (\v -> viaShell ("'" <> shellEscape QuoteSingle v <> "'") `shouldReturn` v) nasty
  it "escapes a value inside double quotes so that they expand to it" $
    mapM_ (\v -> viaShell ("\"" <> shellEscape QuoteDouble v <> "\"") `shouldReturn` v) nasty
  it "names a distinct internal builtin for each quoting" $
    map fst shellEscapeBuiltins `shouldBe` ["%shellWord", "%shellSingle", "%shellDouble", "%shellReopened", "%shellBackquoted"]

  describe "places a hole of a command string" $ do
    for_ printing $ \t ->
      it ("so that its value arrives as it is: " <> show t) $
        for_ nasty $ \v -> case filled t v of
          Left why -> expectationFailure (T.unpack why)
          Right cmd -> readProcess "sh" ["-c", T.unpack cmd] "" `shouldReturn` T.unpack v
    for_ refused $ \t ->
      it ("or refuses it: " <> show t) $
        filled t "v" `shouldSatisfy` either (const True) (const False)
    modifyMaxSuccess (max 300) . modifyMaxDiscardRatio (max 50) $
      prop "so that no shell runs any of a value, whatever is around it" $
        forAll template $ \t -> forAll hostile $ \v ->
          ('@' `elem` t) ==> case filled t v of
            Left _ -> property Discard
            Right cmd -> ioProperty $ do
              -- Any others, as "bash dash", for a longer run by hand.
              shells <- maybe ["sh"] words <$> lookupEnv "LASK_TEST_SHELLS"
              out <- for shells $ \sh ->
                maybe "" (\(_, o, e) -> o <> e) <$> timeout 5000000 (readProcessWithExitCode sh ["-c", T.unpack cmd] "")
              pure (counterexample (T.unpack cmd) (not (any (T.isInfixOf "INJ" . T.pack) out)))
