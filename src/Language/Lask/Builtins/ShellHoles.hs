{-# LANGUAGE OverloadedStrings #-}

-- | Where the holes of a command string sit, as the shell will read
-- them (spec 6.6, "Escaping"): the quoting each value has to be escaped
-- for, or why no escaping keeps the value from being read as something
-- else.
--
-- Unlike the reading of "Language.Lask.Syntax.Shell", which stops where
-- it cannot go on, this one has to answer for every hole. Where shells
-- read a construct differently, or where its end cannot be told, the
-- holes after it are refused: what is not known to be safe is an error,
-- never a guess.
module Language.Lask.Builtins.ShellHoles
  ( Atom (..),
    Place (..),
    Quoting (..),
    holePlaces,
  )
where

import Control.Monad (unless, when)
import Control.Monad.State.Strict (State, execState, gets, modify')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)

-- | A character of the literal text, or a hole by its number. A hole
-- written @#!{e}@ is shell source of the author's, and is given as
-- 'Raw'.
data Atom = Lit Char | Hole Int | Raw
  deriving (Show, Eq)

data Quoting
  = Unquoted
  | InSingle
  | InDouble
  | -- | In double quotes that are closed for the value and reopened:
    -- right after a @$@ or a variable's name, which the value would
    -- continue, and in a command substitution, where the bash 3.2 of
    -- macOS expands the braces of a value in plain double quotes.
    Reopened
  deriving (Show, Eq)

data Place
  = -- | The quoting, and whether it is inside backquotes, which take
    -- one more escaping.
    Place Quoting Bool
  | Refused Text
  deriving (Show, Eq)

data S = S
  { sRest :: [Atom],
    sPlaces :: Map Int Place,
    -- | Why nothing further can be placed.
    sLost :: Maybe Text
  }

type M = State S

data Ctx = Ctx
  { -- | Inside backquotes.
    cBack :: Bool,
    -- | Inside any command substitution, whose end shells find in
    -- different ways.
    cNested :: Bool,
    -- | Inside something no hole can be in, and why.
    cRefuse :: Maybe Text
  }

holePlaces :: [Atom] -> Map Int Place
holePlaces as = sPlaces (execState (script (Ctx False False Nothing) False) (S as Map.empty Nothing))

-- Reading -------------------------------------------------------------------

next :: M (Maybe Atom)
next = do
  r <- gets sRest
  case r of
    [] -> pure Nothing
    a : as -> Just a <$ modify' (\s -> s {sRest = as})

peek :: M [Atom]
peek = gets sRest

skip :: Int -> M ()
skip n = modify' (\s -> s {sRest = drop n (sRest s)})

lose :: Text -> M ()
lose why = modify' (\s -> s {sLost = maybe (Just why) Just (sLost s)})

refuse :: Int -> Text -> M ()
refuse i why = modify' (\s -> s {sPlaces = Map.insert i (Refused why) (sPlaces s)})

place :: Ctx -> Int -> Quoting -> M ()
place ctx i q = do
  lost <- gets sLost
  case (cRefuse ctx, lost) of
    (Just why, _) -> refuse i why
    (_, Just why) -> refuse i why
    _ -> modify' (\s -> s {sPlaces = Map.insert i (Place q (cBack ctx)) (sPlaces s)})

-- | The word being read: none, its literal text, reversed, or one with
-- something quoted or expanded in it.
data Word' = NoWord | Literal String | Opaque

-- | A script: the whole string, the inside of backquotes, or with
-- @paren@ the inside of @$(@, up to its @)@.
script :: Ctx -> Bool -> M ()
script ctx paren = go (0 :: Int) True NoWord []
  where
    go depth start w docs = do
      -- @start@: a command may begin at this word.
      let opaque = go depth start Opaque docs
          start' = case w of
            NoWord -> start
            Literal t -> start && (reverse t `elem` reserved || '=' `elem` t)
            Opaque -> False
          endWord = case w of
            Literal t
              | start, reverse t == "case", paren -> lose afterCase
            _ -> pure ()
          separate s = endWord >> go depth s NoWord docs
      a <- next
      ahead <- peek
      case a of
        Nothing -> pure ()
        Just Raw -> opaque
        Just (Hole i) -> place ctx i Unquoted >> opaque
        Just (Lit c) -> case c of
          '\\' -> case ahead of
            Lit '\n' : _ -> skip 1 >> go depth start w docs
            Hole i : _ -> skip 1 >> refuse i afterBackslash >> opaque
            _ -> skip 1 >> opaque
          '\'' -> single ctx >> opaque
          '"' -> double ctx >> opaque
          '`' -> backquoted ctx False >> opaque
          '$' -> case ahead of
            Lit '\'' : _ -> skip 1 >> ansi >> opaque
            Hole i : _ -> skip 1 >> refuse i afterDollar >> opaque
            _ -> expansion ctx False >> opaque
          '#' | NoWord <- w -> comment >> go depth start NoWord docs
          '\n' -> do
            endWord
            mapM_ hereBody (reverse docs)
            go depth True NoWord []
          _ | c == ' ' || c == '\t' -> separate start'
          _ | c == ';' || c == '&' || c == '|' -> separate True
          '('
            | NoWord <- w, start, Lit '(' : _ <- ahead -> skip 1 >> arithmetic ctx '(' ')' 2 >> go depth False Opaque docs
            | otherwise -> endWord >> go (depth + 1) True NoWord docs
          ')'
            | paren && depth == 0 -> endWord
            | otherwise -> endWord >> go (max 0 (depth - 1)) True NoWord docs
          '<' -> case ahead of
            Lit '<' : Lit '<' : _ -> skip 2 >> separate start'
            Lit '<' : _ -> do
              skip 1
              endWord
              when (cNested ctx) (lose afterNestedDocument)
              doc <- delimiter
              go depth start' NoWord (maybe docs (: docs) doc)
            Lit '(' : _ -> skip 1 >> endWord >> script ctx {cNested = True} True >> go depth start' Opaque docs
            _ -> separate start'
          '>' -> case ahead of
            Lit '(' : _ -> skip 1 >> endWord >> script ctx {cNested = True} True >> go depth start' Opaque docs
            _ -> separate start'
          _ -> case w of
            NoWord -> go depth start (Literal [c]) docs
            Literal t -> go depth start (Literal (c : t)) docs
            Opaque -> opaque

    reserved = ["if", "then", "elif", "else", "while", "until", "do", "!", "{", "time"] :: [String]

    comment = do
      as <- peek
      let (inside, rest) = break (== Lit '\n') as
      sequence_ [refuse i inComment | Hole i <- inside]
      modify' (\s -> s {sRest = rest})
      -- Some shells look for the end of a substitution through the
      -- quotes of a comment.
      when (cNested ctx) (lose afterNestedComment)

    ansi = do
      as <- peek
      let (inside, rest) = break (== Lit '\'') as
      sequence_ [refuse i inAnsi | Hole i <- inside]
      -- With a backslash in it, where it ends depends on whether the
      -- shell has this quoting.
      when (Lit '\\' `elem` inside) (lose afterAnsi)
      modify' (\s -> s {sRest = drop 1 rest})

-- | The rest of a single-quoted region.
single :: Ctx -> M ()
single ctx = do
  a <- next
  case a of
    Nothing -> pure ()
    Just (Lit '\'') -> pure ()
    Just (Hole i) -> place ctx i InSingle >> single ctx
    Just _ -> single ctx

-- | The rest of a double-quoted region. @joins@ says whether what was
-- just read is a @$@ or a variable's name.
double :: Ctx -> M ()
double ctx = go False
  where
    go joins = do
      a <- next
      ahead <- peek
      case a of
        Nothing -> pure ()
        Just (Lit '"') -> pure ()
        Just (Lit '\\') -> case ahead of
          Hole i : _ -> skip 1 >> refuse i afterBackslash >> go False
          _ -> skip 1 >> go False
        Just (Lit '`') -> backquoted ctx True >> go False
        Just (Lit '$') -> expansion ctx True >>= go
        Just (Hole i) -> place ctx i (if joins || cNested ctx then Reopened else InDouble) >> go False
        Just _ -> go False

-- | What follows a @$@. Gives whether a value written next would
-- continue it.
expansion :: Ctx -> Bool -> M Bool
expansion ctx quoted = do
  ahead <- peek
  case ahead of
    Lit '(' : Lit '(' : _ -> skip 2 >> arithmetic ctx '(' ')' 2 >> pure False
    Lit '(' : _ -> skip 1 >> script ctx {cNested = True} True >> pure False
    Lit '[' : _ -> skip 1 >> arithmetic ctx '[' ']' 1 >> pure False
    Lit '{' : _ -> skip 1 >> parameter ctx quoted >> pure False
    Lit c : _
      | nameStart c -> True <$ modify' (\s -> s {sRest = dropWhile nameChar (sRest s)})
      | c `elem` ("@*#?$!-" :: String) || digit c -> False <$ skip 1
      -- The caller reads it: a quote, or an ordinary character.
      | otherwise -> pure False
    _ -> pure True
  where
    nameStart c = c == '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    digit c = c >= '0' && c <= '9'
    nameChar a = case a of
      Lit c -> nameStart c || digit c
      _ -> False

-- | The rest of an arithmetic expansion, whose value the shell
-- evaluates: a subscript in it runs commands in some shells.
arithmetic :: Ctx -> Char -> Char -> Int -> M ()
arithmetic ctx0 open close = go
  where
    ctx = ctx0 {cRefuse = Just inArithmetic}
    go 0 = pure ()
    go d = do
      a <- next
      case a of
        Nothing -> pure ()
        Just (Hole i) -> place ctx i Unquoted >> go d
        Just (Lit c)
          | c == open -> go (d + 1)
          | c == close -> go (d - 1)
          | c == '$' -> expansion ctx True >> go d
          | c == '`' -> backquoted ctx True >> go d
          | c `elem` ("'\"\\" :: String) -> lose afterArithmetic >> go d
        _ -> go d

-- | The rest of a parameter expansion @${...}@.
parameter :: Ctx -> Bool -> M ()
parameter ctx0 quoted = go
  where
    ctx = ctx0 {cRefuse = Just inParameter}
    go = do
      a <- next
      case a of
        Nothing -> pure ()
        Just (Hole i) -> place ctx i Unquoted >> go
        Just (Lit c) -> case c of
          '}' -> pure ()
          '\\' -> do
            ahead <- peek
            case ahead of
              Hole _ : _ -> go
              _ -> skip 1 >> go
          -- Whether it quotes in double quotes depends on the shell.
          '\'' | quoted -> lose afterParameter >> go
               | otherwise -> single ctx >> go
          '"' -> double ctx >> go
          '$' -> expansion ctx quoted >> go
          '`' -> backquoted ctx quoted >> go
          '{' -> lose afterParameter >> go
          _ -> go
        _ -> go

-- | A backquoted substitution: its text is read to the next unescaped
-- backquote, a backslash is removed before what it escapes there, and
-- the rest is a script.
backquoted :: Ctx -> Bool -> M ()
backquoted ctx quoted = do
  body <- collect []
  rest <- peek
  modify' (\s -> s {sRest = body})
  script inner False
  modify' (\s -> s {sRest = rest})
  where
    inner = ctx {cBack = True, cNested = True, cRefuse = maybe (if cBack ctx then Just inBackquotes else Nothing) Just (cRefuse ctx)}
    collect acc = do
      a <- next
      ahead <- peek
      case (a, ahead) of
        (Nothing, _) -> pure (reverse acc)
        (Just (Lit '`'), _) -> pure (reverse acc)
        (Just (Lit '\\'), Lit c : _)
          | c `elem` ("\\`$" :: String) || (quoted && c == '"') -> skip 1 >> collect (Lit c : acc)
        (Just x, _) -> collect (x : acc)

-- Here-documents --------------------------------------------------------------

data Doc = Doc {docStrip :: Bool, docQuoted :: Bool, docEnd :: String}

-- | The delimiter after @<<@.
delimiter :: M (Maybe Doc)
delimiter = do
  as <- peek
  let (strip, as1) = case as of
        Lit '-' : r -> (True, r)
        _ -> (False, as)
      (word, rest) = readWord [] False False (dropWhile (`elem` [Lit ' ', Lit '\t']) as1)
  modify' (\s -> s {sRest = rest})
  case word of
    Just (t, q) | not (null t) -> pure (Just (Doc strip q t))
    _ -> Nothing <$ lose afterDocument
  where
    -- Text so far, whether any was quoted, and whether it cannot be
    -- known.
    readWord acc q bad as = case as of
      Lit '\\' : Lit c : r -> readWord (c : acc) True bad r
      Lit c : r
        | c `elem` ("'\"" :: String) ->
            let (inside, r') = break (== Lit c) r
                unknown = any (not . plain) inside
             in readWord (reverse [x | Lit x <- inside] <> acc) True (bad || unknown) (drop 1 r')
        | c `elem` (" \t\n;&|<>()" :: String) -> done
        | c `elem` ("$`" :: String) -> readWord acc q True r
        | otherwise -> readWord (c : acc) q bad r
      -- A hole in it is still to be placed, and refused.
      [] -> done
      _ -> (Nothing, as)
      where
        done = (if bad then Nothing else Just (reverse acc, q), as)
    plain a = case a of
      Lit c -> c `notElem` ("$`\\\n" :: String)
      _ -> False

-- | The lines of a here-document, up to its delimiter. A value may hold
-- a line that is the delimiter, which nothing can escape.
hereBody :: Doc -> M ()
hereBody doc = do
  as <- peek
  unless (null as) $ do
    let (line, rest) = break (== Lit '\n') as
        text = (if docStrip doc then dropWhile (== '\t') else id) [c | Lit c <- line]
        literal = all isLit line
    sequence_ [refuse i inDocument | Hole i <- line]
    modify' (\s -> s {sRest = drop 1 rest})
    unless (literal && text == docEnd doc) $ do
      -- The next line continues this one, so it may not be the end.
      when (not (docQuoted doc) && odd (length (takeWhile (== '\\') (reverse text)))) (lose afterDocument)
      hereBody doc
  where
    isLit a = case a of
      Lit _ -> True
      _ -> False

-- Why a hole is refused -----------------------------------------------------------

variableHint, movedHint :: Text
variableHint = "give the value to a shell variable before it (v=#{...}; ...) and write \"$v\" there"
movedHint = "; give the value to a shell variable before it (v=#{...}; ...) and write \"$v\" here"

afterBackslash, afterDollar, inComment, inAnsi, afterAnsi, inArithmetic, afterArithmetic, inParameter, afterParameter, inBackquotes, inDocument, afterDocument, afterCase, afterNestedComment, afterNestedDocument :: Text
afterBackslash = "right after a backslash, which would escape the first character of the value"
afterDollar = "right after a '$', with which the value would be read as an expansion; write '\\$' for the character"
inComment = "in a comment, which a newline in the value would end"
inAnsi = "in $'...', where shells read a value differently; use '...' or \"...\""
afterAnsi = "after a $'...' that holds a backslash, whose end depends on the shell; use '...' or \"...\" for it"
inArithmetic = "in an arithmetic expression, which the shell evaluates; compute the value in lask"
afterArithmetic = "after an arithmetic expression that holds quotes, whose end depends on the shell" <> movedHint
inParameter = "in a parameter expansion ${...}; " <> variableHint
afterParameter = "after a parameter expansion ${...} whose end depends on the shell" <> movedHint
inBackquotes = "in backquotes inside backquotes; use $(...)"
inDocument = "in a here-document, which a line of the value could end; " <> variableHint
afterDocument = "after a here-document whose end cannot be told" <> movedHint
afterCase = "after 'case' in a command substitution, whose end depends on the shell" <> movedHint
afterNestedComment = "after a comment in a command substitution, whose end depends on the shell" <> movedHint
afterNestedDocument = "after a here-document in a command substitution, whose end depends on the shell" <> movedHint
