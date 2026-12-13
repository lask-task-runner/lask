{-# LANGUAGE OverloadedStrings #-}

-- | Lexer for Lask (spec chapter 3, plus the lexical rules of 6.6
-- command expressions and 6.7 environment expressions).
--
-- Produces a flat stream of 'Spanned' 'Token's in which newlines are
-- explicit ('TNewline'). Statement-continuation rules (spec 6.5) are
-- applied afterwards by "Language.Lask.Lexer.Layout".
--
-- Interpolations (@#{...}@) and the optional @[env]@ part of command
-- expressions are captured as nested token streams inside the token,
-- so the parser never needs lexer modes.
module Language.Lask.Lexer
  ( lexTokens,
    lexTokensWithComments,
    lexLayout,
  )
where

import Control.Monad (guard)
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Control.Monad.State.Strict (State, lift, modify, runState)
import Data.Char (chr, isDigit, isHexDigit)
import qualified Data.Char as Char
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Void (Void)
import Language.Lask.Diagnostic (Diagnostic, mkDiagnostic)
import Language.Lask.ErrorCode (ErrorCode (ESyntaxUnexpectedToken), Stage (StageSyntax))
import Language.Lask.Lexer.Layout (layout)
import Language.Lask.Lexer.Token
import Language.Lask.Number (fitNumber)
import Language.Lask.Span (Position (..), Span (Span))
import Text.Megaparsec hiding (State, Token, Tokens)
import Text.Megaparsec.Char (char)

-- Comments are lexically whitespace (spec 3.3) but their spans are
-- collected on the side for editor tooling (semantic highlighting).
-- | The lexer reads the line starts of its input to place a position
-- (see 'getPos'), and collects the spans of comments.
type Lexer = ParsecT Void Text (ReaderT LineStarts (State [Span]))

-- | The file name, the offset of the first character of each line,
-- the first line first, and the source itself, from which a line's
-- indentation is read (see 'indentAt').
data LineStarts = LineStarts FilePath (V.Vector Int) Text

lineStarts :: FilePath -> Text -> LineStarts
lineStarts file src = LineStarts file (V.fromList (0 : [i + 1 | (i, c) <- zip [0 ..] (T.unpack src), c == '\n'])) src

-- | The position of an offset: its line, and its column counted in
-- characters (Unicode scalar values) from 1, a tab or a wide character
-- being one like any other (spec 14). Megaparsec's own column advances
-- a tab to the next multiple of eight and counts a wide character as
-- two, which no editor protocol shares.
positionAt :: LineStarts -> Int -> Position
positionAt ls@(LineStarts file starts _) o = Position file (i + 1) (o - starts V.! i + 1)
  where
    i = lineIndex ls o

-- | The index of the last line that starts at or before an offset.
lineIndex :: LineStarts -> Int -> Int
lineIndex (LineStarts _ starts _) o = go 0 (V.length starts - 1)
  where
    go lo hi
      | lo >= hi = lo
      | otherwise =
          let mid = (lo + hi + 1) `div` 2
           in if starts V.! mid <= o then go mid hi else go lo (mid - 1)

-- | The indentation of the line an offset is on: the number of spaces
-- and tabs that begin it, a tab counting as one.
indentAt :: LineStarts -> Int -> Int
indentAt ls@(LineStarts _ starts src) o =
  T.length (T.takeWhile isHSpace (T.drop (starts V.! lineIndex ls o) src))

isHSpace :: Char -> Bool
isHSpace c = c == ' ' || c == '\t'

getPos :: Lexer Position
getPos = do
  o <- getOffset
  ls <- lift ask
  pure (positionAt ls o)

-- | Tokenize a module source. Newlines are kept as 'TNewline'.
lexTokens :: FilePath -> Text -> Either Diagnostic [Spanned Token]
lexTokens file src = fst <$> lexTokensWithComments file src

-- | Tokenize, also returning the source spans of comments (in order).
lexTokensWithComments :: FilePath -> Text -> Either Diagnostic ([Spanned Token], [Span])
lexTokensWithComments file src =
  case runState (runReaderT (runParserT pModuleTokens file src) ls) [] of
    (Left bundle, _) -> Left (bundleToDiagnostic ls bundle)
    (Right ts, comments) -> Right (ts, reverse comments)
  where
    ls = lineStarts file src

-- | Tokenize and apply the newline-significance rules (spec 6.5).
lexLayout :: FilePath -> Text -> Either Diagnostic [Spanned Token]
lexLayout file src = layout <$> lexTokens file src

pModuleTokens :: Lexer [Spanned Token]
pModuleTokens = sc *> manyTill (spanned pToken <* sc) eof

-- | Skip spaces, tabs and comments (but not newlines).
sc :: Lexer ()
sc =
  skipMany $
    choice
      [ skipSome (satisfy (\c -> c == ' ' || c == '\t')),
        recordSpan lineComment,
        recordSpan blockComment
      ]

recordSpan :: Lexer () -> Lexer ()
recordSpan p = do
  start <- getPos
  p
  end <- getPos
  lift (modify (Span start end :))

lineComment :: Lexer ()
lineComment = do
  _ <- chunk "//"
  _ <- takeWhileP Nothing (\c -> c /= '\n' && c /= '\r')
  pure ()

-- | Block comments nest (spec 3.1).
blockComment :: Lexer ()
blockComment = do
  _ <- chunk "/*"
  go 1
  where
    go :: Int -> Lexer ()
    go 0 = pure ()
    go depth =
      choice
        [ chunk "*/" *> go (depth - 1),
          chunk "/*" *> go (depth + 1),
          anySingle *> go depth,
          fail "unterminated block comment"
        ]

spanned :: Lexer Token -> Lexer (Spanned Token)
spanned p = do
  start <- getPos
  t <- p
  end <- getPos
  pure (Spanned (Span start end) t)

-- | One token. Punctuation and names are most of what a module is
-- made of, and their first character tells them apart from every
-- other kind of token, so they are read directly; trying the kinds in
-- turn, as 'pTokenAny' does, is most of what lexing a module takes.
-- What reads nothing goes through 'pTokenAny', for its error.
pToken :: Lexer Token
pToken = do
  input <- getInput
  case T.uncons input of
    Just (c, _)
      | c == '\n' -> TNewline <$ char '\n'
      | Char.isAsciiLower c || Char.isAsciiUpper c || c == '_' -> pIdentOrKeyword
      | (lexeme, t) : _ <- [p | p@(l, _) <- punctuation, l `T.isPrefixOf` input] -> t <$ chunk lexeme
    _ -> pTokenAny

-- | The kinds of token, each tried in turn.
pTokenAny :: Lexer Token
pTokenAny =
  choice
    [ TNewline <$ pNewline,
      pCommand,
      pEnvHead,
      pNumber,
      pRawString,
      pInterpString,
      pIdentOrKeyword,
      pPunct
    ]

pNewline :: Lexer ()
pNewline = () <$ chunk "\r\n" <|> () <$ char '\n'

-- Numbers ---------------------------------------------------------------

-- | Unsigned decimal with optional fraction (spec 3.3). @1.foo@ lexes
-- as the number @1@ followed by an accessor dot. A literal beyond the
-- range of Number (4.1) is a syntax error, reported where it starts.
pNumber :: Lexer Token
pNumber = do
  start <- getOffset
  intPart <- takeWhile1P (Just "digit") isDigit
  fracPart <- optional $ try $ do
    _ <- char '.'
    takeWhile1P (Just "digit") isDigit
  let txt = intPart <> maybe "" ("." <>) fracPart
  case fitNumber (read (T.unpack txt)) of
    Just n -> pure (TNumber n)
    Nothing -> do
      setOffset start
      fail "number literal is outside the range of Number (about 1.8e308)"

-- Strings ---------------------------------------------------------------

-- | Raw string @'...'@: no escapes, may contain newlines, cannot
-- contain @'@ (spec 3.3).
pRawString :: Lexer Token
pRawString = do
  _ <- char '\''
  content <- takeWhileP Nothing (/= '\'')
  _ <- char '\'' <?> "closing '"
  pure (TRawString content)

-- | Interpreted string @"..."@ with escapes and @#{...}@ interpolation.
pInterpString :: Lexer Token
pInterpString = do
  _ <- char '"'
  parts <- many pStrPart
  _ <- char '"' <?> "closing \""
  pure (TString (mergeChunks parts))
  where
    pStrPart =
      choice
        [ Interp <$> (chunk "#{" *> pNestedUntil TLBrace TRBrace),
          chunked pEscape,
          chunked (takeWhile1P Nothing plainChar),
          chunked ("#" <$ char '#') -- '#' not followed by '{'
        ]
    plainChar c =
      c /= '"' && c /= '\\' && c /= '\n' && c /= '\r' && c /= '#'

pEscape :: Lexer Text
pEscape = do
  _ <- char '\\'
  c <- anySingle <?> "escape character"
  case c of
    '\\' -> pure "\\"
    '"' -> pure "\""
    'n' -> pure "\n"
    'r' -> pure "\r"
    't' -> pure "\t"
    'u' -> do
      _ <- char '{'
      hexDigits <- takeWhile1P (Just "hex digit") isHexDigit
      _ <- char '}'
      -- Summed in an Integer, so that no number of digits wraps
      -- around into range.
      let n = T.foldl' (\acc d -> acc * 16 + toInteger (Char.digitToInt d)) 0 hexDigits :: Integer
      if n > 0x10FFFF
        then fail "unicode escape out of range"
        else
          if n >= 0xD800 && n <= 0xDFFF
            then fail "unicode escape names a surrogate, which is not a character"
            else pure (T.singleton (chr (fromInteger n)))
    _ -> fail ("invalid escape sequence: \\" <> [c])

-- Environment heads -----------------------------------------------------

-- | @#@ followed by at least one @env_char@ (spec 3.3). A bare @#@ is
-- a lexical error outside interpolation contexts.
pEnvHead :: Lexer Token
pEnvHead = do
  _ <- char '#'
  body <- takeWhile1P (Just "environment character") isEnvChar
  pure (TEnvHead body)

isEnvChar :: Char -> Bool
isEnvChar c =
  Char.isAsciiLower c
    || Char.isAsciiUpper c
    || isDigit c
    || c `elem` ("/:.-_@" :: String)

-- Identifiers and keywords ----------------------------------------------

pIdentOrKeyword :: Lexer Token
pIdentOrKeyword = do
  first <- satisfy (\c -> Char.isAsciiLower c || Char.isAsciiUpper c || c == '_')
  rest <- takeWhileP Nothing isIdentChar
  let word = T.cons first rest
  pure $ case keywordFromText word of
    Just k -> TKw k
    Nothing
      | word == "true" -> TBool True
      | word == "false" -> TBool False
      | word == "null" -> TNull
      | Char.isAsciiUpper first -> TUpperId word
      | otherwise -> TLowerId word

isIdentChar :: Char -> Bool
isIdentChar c =
  Char.isAsciiLower c || Char.isAsciiUpper c || isDigit c || c == '_'

-- Command expressions ----------------------------------------------------

-- | @$[stream][ \[env\] ] shell-string@ up to (not including) the
-- terminating newline, the string starting on the next line when
-- nothing follows the head on its own (see 'pCommandString'), or @$[stream][ \[env\] ] { shell-string }@ up
-- to its closing brace (spec 6.6). Stream selector and @[env]@ must
-- directly follow @$@ without whitespace; otherwise they are part of
-- the command string. Whitespace before the brace is not significant.
pCommand :: Lexer Token
pCommand = do
  _ <- char '$'
  stream <-
    option
      StreamOut
      ( StreamOut <$ char '1'
          <|> StreamErr <$ char '2'
          <|> StreamAll <$ char '*'
      )
  envToks <- optional (char '[' *> pNestedUntil TLBracket TRBracket)
  _ <- takeWhileP Nothing (\c -> c == ' ' || c == '\t')
  open <- optional (getSourcePos <* char '{')
  case open of
    Just pos -> TBracedCommand stream envToks <$> pBracedString pos
    Nothing -> TCommand stream envToks <$> pCommandString

-- | An unbraced command string (spec 6.6). When nothing follows the
-- head on its line, the string is the next line, which must be
-- indented deeper than the line of the head; a command string is
-- never empty.
pCommandString :: Lexer [StrPart]
pCommandString = do
  _ <- takeWhileP Nothing isHSpace -- leading trim
  _ <- optional (try pNextLine)
  parts <- many pCmdPart
  case trimTrailing (mergeChunks parts) of
    [] -> fail "a command cannot be empty: write it after the '$' on the same line, or on the next line indented deeper than this one"
    ps -> pure ps
  where
    -- The newline that ends the head's line, and the indentation of
    -- the next line, which is deeper than the head's and not blank.
    pNextLine = do
      o <- getOffset
      ls <- lift ask
      pNewline
      ind <- takeWhileP Nothing isHSpace
      _ <- lookAhead (satisfy (\c -> c /= '\n' && c /= '\r'))
      guard (T.length ind > indentAt ls o)
    pCmdPart =
      choice
        [ chunked ("#{" <$ chunk "\\#{"),
          chunked ("#!{" <$ chunk "\\#!{"),
          chunked ("" <$ try (char '\\' *> pNewline)), -- line continuation
          Interp <$> (chunk "#{" *> pNestedUntil TLBrace TRBrace),
          RawInterp <$> (chunk "#!{" *> pNestedUntil TLBrace TRBrace),
          chunked (takeWhile1P Nothing plainChar),
          chunked (T.singleton <$> satisfy (\c -> c /= '\n' && c /= '\r'))
        ]
    plainChar c =
      c /= '\n' && c /= '\r' && c /= '\\' && c /= '#'

-- | The inside of a braced command, @${ ... }@, through its closing
-- brace (spec 6.6). Braces are counted whatever the shell quoting, as
-- a hole's are; a brace written after @\\@ is not counted and is
-- kept as written, backslash and all, because that is what the shell
-- and its regular expressions read. Newlines are part of the string,
-- and whitespace at either end is removed.
pBracedString :: SourcePos -> Lexer [StrPart]
pBracedString open = do
  _ <- takeWhileP Nothing (\c -> c == ' ' || c == '\t' || c == '\n' || c == '\r') -- leading trim
  parts <- go (0 :: Int)
  case trimBracedEnd (mergeChunks parts) of
    [] -> fail "a command between braces cannot be empty"
    ps -> pure ps
  where
    go depth
      | depth == 0 = ([] <$ char '}') <|> more depth
      | otherwise = more depth
    more depth = do
      (p, depth') <- part depth
      (p :) <$> go depth'
    same p = (\x -> (x, 0)) <$> p
    part depth =
      fmap (\(x, d) -> (x, depth + d)) . choice $
        [ same (chunked ("#{" <$ chunk "\\#{")),
          same (chunked ("#!{" <$ chunk "\\#!{")),
          same (chunked ("" <$ try (char '\\' *> pNewline))), -- line continuation
          same (chunked (try (char '\\' *> satisfy (\c -> c /= '\n' && c /= '\r')) >>= \c -> pure (T.pack ['\\', c]))),
          same (chunked (T.singleton <$> char '\\')),
          same (Interp <$> (chunk "#{" *> pNestedUntil TLBrace TRBrace)),
          same (RawInterp <$> (chunk "#!{" *> pNestedUntil TLBrace TRBrace)),
          (\x -> (x, 1)) <$> chunked ("{" <$ char '{'),
          (\x -> (x, -1)) <$> chunked ("}" <$ char '}'),
          same (chunked ("\n" <$ chunk "\r\n")),
          same (chunked (takeWhile1P Nothing plainChar)),
          same (chunked (T.singleton <$> satisfy (\c -> c == '#' || c == '\r'))),
          eof *> fail ("the command opened with '{' on line " <> show (unPos (sourceLine open)) <> " has no closing '}'")
        ]
    plainChar c = c /= '\\' && c /= '#' && c /= '{' && c /= '}' && c /= '\r'

-- | Remove the whitespace, newlines included, that ends a braced
-- command string. The start is trimmed by consuming it, so that the
-- spans of what follows stay where the source has them.
trimBracedEnd :: [StrPart] -> [StrPart]
trimBracedEnd = reverse . go . reverse
  where
    go (Chunk sp c : rest) =
      let c' = dropTrailingSpace (\x -> x == ' ' || x == '\t' || x == '\n') c
       in if T.null c' then go rest else Chunk sp c' : rest
    go ps = ps

-- | Lex a nested token stream until the matching closer (exclusive).
-- Newlines inside the capture are dropped: the capture is by
-- definition enclosed in brackets/braces, where newlines are not
-- significant (spec 6.5).
pNestedUntil :: Token -> Token -> Lexer [Spanned Token]
pNestedUntil openTok closeTok = go (1 :: Int) []
  where
    go depth acc = do
      sc
      t <- spanned pToken <?> "token before closing delimiter"
      let v = spannedValue t
      if v == closeTok && depth == 1
        then pure (reverse acc)
        else
          if v == closeTok
            then go (depth - 1) (t : acc)
            else
              if v == openTok
                then go (depth + 1) (t : acc)
                else
                  if v == TNewline
                    then go depth acc
                    else go depth (t : acc)

-- String part helpers ----------------------------------------------------

-- | Tag a chunk producer with the source span it consumed.
chunked :: Lexer Text -> Lexer StrPart
chunked p = do
  start <- getPos
  t <- p
  end <- getPos
  pure (Chunk (Span start end) t)

mergeChunks :: [StrPart] -> [StrPart]
mergeChunks = filter notEmpty . foldr step []
  where
    step (Chunk sa a) (Chunk sb b : rest) = Chunk (sa <> sb) (a <> b) : rest
    step p rest = p : rest
    notEmpty (Chunk _ "") = False
    notEmpty _ = True

trimTrailing :: [StrPart] -> [StrPart]
trimTrailing ps = case reverse ps of
  (Chunk sp c : rest) ->
    let c' = dropTrailingSpace (\x -> x == ' ' || x == '\t') c
     in reverse (if T.null c' then rest else Chunk sp c' : rest)
  _ -> ps

-- | Drop the whitespace that ends a command string, but not a space or
-- tab written after @\\@: the shell reads that one as part of a word
-- (spec 6.6). The backslash itself may be escaped, as in @\\\\ @.
dropTrailingSpace :: (Char -> Bool) -> Text -> Text
dropTrailingSpace isSpace' t = case T.unsnoc t of
  Just (rest, c)
    | isSpace' c && even (T.length (T.takeWhileEnd (== '\\') rest)) -> dropTrailingSpace isSpace' rest
  _ -> t

-- Punctuation and operators ----------------------------------------------

-- | Punctuation, by its lexemes: of two that begin alike, the longer
-- first.
punctuation :: [(Text, Token)]
punctuation =
  [ ("...", TEllipsis),
    ("->", TArrow),
    ("--", TDashDash),
    ("|>", TOp OpPipeR),
    ("||", TOp OpOr),
    ("<|", TOp OpPipeL),
    ("<<", TOp OpCompL),
    ("<=", TOp OpLe),
    (">>", TOp OpCompR),
    (">=", TOp OpGe),
    ("==", TOp OpEq),
    ("!=", TOp OpNe),
    -- Before the bare '!' so the secret marker (spec 6.10) is one
    -- lexeme, mirroring how '--' shadows a '-' pair (6.1).
    ("!!", TBangBang),
    ("&&", TOp OpAnd),
    ("!", TOp OpNot),
    ("<", TOp OpLt),
    (">", TOp OpGt),
    ("=", TAssign),
    ("+", TOp OpAdd),
    ("-", TOp OpSub),
    ("*", TOp OpMul),
    ("/", TOp OpDiv),
    ("(", TLParen),
    (")", TRParen),
    ("[", TLBracket),
    ("]", TRBracket),
    ("{", TLBrace),
    ("}", TRBrace),
    ("|", TPipe),
    ("&", TAmp),
    ("?", TQuestion),
    (",", TComma),
    (":", TColon),
    (";", TSemi),
    (".", TDot),
    ("\\", TBackslash)
  ]

pPunct :: Lexer Token
pPunct = choice [t <$ chunk l | (l, t) <- punctuation]

-- Diagnostics -------------------------------------------------------------

bundleToDiagnostic :: LineStarts -> ParseErrorBundle Text Void -> Diagnostic
bundleToDiagnostic ls bundle =
  let err = NE.head (bundleErrors bundle)
      pos = positionAt ls (errorOffset err)
      msg = T.pack (parseErrorTextPretty err)
   in mkDiagnostic
        ESyntaxUnexpectedToken
        StageSyntax
        (Span pos pos)
        (T.strip msg)
