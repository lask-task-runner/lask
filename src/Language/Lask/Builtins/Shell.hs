{-# LANGUAGE OverloadedStrings #-}

-- | Escaping of the holes of a command string (spec 6.6) and
-- @shell_quote@ (15.5).
module Language.Lask.Builtins.Shell
  ( ShellQuoting (..),
    escapeCommand,
    shellEscape,
    shellEscapeBuiltin,
    shellEscapeBuiltins,
    shellQuote,
    shellWords,
    rawBuiltin,
  )
where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Language.Lask.Builtins.ShellHoles
import Language.Lask.Core.AST
import Language.Lask.Span (Span)

-- | Escape every hole of a command string (spec 6.6) for where the
-- shell will read it, so that its value reaches the command as text:
-- one word outside quotes, the inside of the quotes it is written in.
-- A hole written @#!{e}@, which the elaborator marks with 'rawBuiltin',
-- is substituted as it is.
--
-- Gives as well the holes no escaping can do that for, each with where
-- it is and why (see "Language.Lask.Builtins.ShellHoles"). A command
-- string that has one must not run.
escapeCommand :: Core -> (Core, [(Span, Text)])
escapeCommand (Core sp (CStr ps)) = (Core sp (CStr [p | (p, _) <- escaped]), concatMap snd escaped)
  where
    numbered = zip [0 ..] ps
    places = holePlaces (concatMap atoms numbered)
    atoms (_, CPText t) = map Lit (T.unpack t)
    atoms (i, CPExpr c)
      | isRaw c = [Raw]
      | otherwise = [Hole i]
    escaped = map one numbered
    one (_, p@(CPText _)) = (p, [])
    one (i, p@(CPExpr c))
      | isRaw c = (p, [])
      | otherwise = case Map.lookup i places of
          Just (Place q back) -> (CPExpr ((if back then apply InBackquotes else id) (apply (quoting q) c)), [])
          Just (Refused why) -> (p, [(coreSpan c, why)])
          Nothing -> (p, [(coreSpan c, "where the shell's reading of it cannot be told")])
    isRaw c = case coreF c of
      CApp (Core _ (CVar (BuiltinRef n))) _ _ -> n == rawBuiltin
      _ -> False
    quoting q = case q of
      Unquoted -> QuoteNone
      InSingle -> QuoteSingle
      InDouble -> QuoteDouble
      Reopened -> QuoteReopened
    apply q c =
      let at = coreSpan c
       in Core at (CApp (Core at (CVar (BuiltinRef (shellEscapeBuiltin q)))) [Core at (CStr [CPExpr c])] [])
escapeCommand c = (c, [])

-- | The internal builtin that marks a hole written @#!{e}@ (spec 6.6):
-- the identity on its string, which escaping leaves alone. No program
-- can write its name.
rawBuiltin :: Text
rawBuiltin = "%raw"

-- | What a value is escaped for: the shell quoting a hole of a command
-- string sits in, or the backquotes around that.
data ShellQuoting
  = QuoteNone
  | QuoteSingle
  | QuoteDouble
  | -- | In double quotes that are closed for the value and reopened.
    QuoteReopened
  | -- | Text already escaped, written inside backquotes, which remove a
    -- backslash before a backslash, a backquote and a @$@.
    InBackquotes
  deriving (Show, Eq, Enum, Bounded)

-- | The text that expands to exactly the value where the hole is: one
-- word outside quotes, the inside of the quotes otherwise.
shellEscape :: ShellQuoting -> Text -> Text
shellEscape QuoteNone = shellQuote
shellEscape QuoteSingle = T.replace "'" "'\\''"
shellEscape QuoteDouble = T.concatMap (\c -> if c `elem` ("\\\"$`" :: String) then T.pack ['\\', c] else T.singleton c)
shellEscape QuoteReopened = \v -> "\"" <> shellQuote v <> "\""
shellEscape InBackquotes = T.concatMap (\c -> if c `elem` ("\\$`" :: String) then T.pack ['\\', c] else T.singleton c)

-- | One POSIX shell word that expands to exactly the value.
shellQuote :: Text -> Text
shellQuote v = "'" <> shellEscape QuoteSingle v <> "'"

-- | An argument vector as POSIX shell words, for a log line (spec
-- 11.8, 12.3): a word a shell would take as it stands is written
-- bare, and any other, the empty one included, is single-quoted, so
-- that the line records where each argument begins and ends.
--
-- >>> shellWords ["echo", "a b", "", "it's", "--x=1"]
-- "echo 'a b' '' 'it'\\''s' --x=1"
shellWords :: [Text] -> Text
shellWords = T.unwords . map word
  where
    word w
      | not (T.null w), T.all plain w = w
      | otherwise = shellQuote w
    plain c = isAsciiUpper c || isAsciiLower c || isDigit c || c `elem` ("_@%+=:,./-" :: String)

-- | The internal builtin the elaborator applies to a hole in this
-- quoting. No program can write its name.
shellEscapeBuiltin :: ShellQuoting -> Text
shellEscapeBuiltin q = case q of
  QuoteNone -> "%shellWord"
  QuoteSingle -> "%shellSingle"
  QuoteDouble -> "%shellDouble"
  QuoteReopened -> "%shellReopened"
  InBackquotes -> "%shellBackquoted"

-- | Every internal escaping builtin, with the quoting it escapes for.
shellEscapeBuiltins :: [(Text, ShellQuoting)]
shellEscapeBuiltins = [(shellEscapeBuiltin q, q) | q <- [minBound .. maxBound]]
