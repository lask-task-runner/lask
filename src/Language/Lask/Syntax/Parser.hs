{-# LANGUAGE OverloadedStrings #-}

-- | Parser for the surface language (spec chapters 4-6).
--
-- Operates on the layouted token stream from "Language.Lask.Lexer":
-- every remaining 'TNewline' is a statement\/declaration terminator.
--
-- A small push-back buffer (carried in a 'State' layer) lets the type
-- parser split @>>@ into two closing angles (@Array\<Array\<Number>>@)
-- and @>=@ into a closing angle plus @=@. Push-backs are created only
-- by 'closeAngle' and are always consumed by the directly following
-- token match, so they never interact with backtracking.
module Language.Lask.Syntax.Parser
  ( parseModule,
    parseModuleWithComments,
    parseExpr,
  )
where

import Control.Monad (unless, void, when)
import Control.Monad.State.Strict (State, evalState, get, lift, modify, put)
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Control.Monad.Combinators.Expr (Operator (InfixL), makeExprParser)
import Language.Lask.Diagnostic (Diagnostic (..), mkDiagnostic, withNote)
import Language.Lask.ErrorCode (ErrorCode (ESyntaxUnexpectedToken), Stage (StageSyntax))
import Language.Lask.Lexer (lexLayout, lexTokensWithComments)
import Language.Lask.Lexer.Layout (layout)
import Language.Lask.Lexer.Token
import Language.Lask.Span (Position (..), Span (..), fromSourcePos)
import Language.Lask.Syntax.AST
import Language.Lask.Syntax.TokenStream
import Text.Megaparsec hiding (State, Token, Tokens, token)
import qualified Text.Megaparsec as MP
import Language.Lask.Types (Refinement (..))

type P = ParsecT Void TokStream (State [Spanned Token])

-- Entry points -------------------------------------------------------------

-- | Parse a module, reporting a syntax error in each top-level
-- declaration that has one (spec 14.3). A lexical error is the only
-- one reported.
parseModule :: FilePath -> Text -> Either [Diagnostic] Module
parseModule file src = fst <$> parseModuleWithComments file src

-- | 'parseModule', with the spans of the module's comments, which the
-- lexer finds on the way: what reads documentation comments (spec 3.1)
-- then need not lex the source again.
parseModuleWithComments :: FilePath -> Text -> Either [Diagnostic] (Module, [Span])
parseModuleWithComments file src = do
  (toks, comments) <- either (Left . pure) Right (lexTokensWithComments file src)
  m <- either (Left . NE.toList) Right (runP pModule file (layout toks))
  pure (m, comments)

parseExpr :: FilePath -> Text -> Either Diagnostic Expr
parseExpr file src = do
  toks <- lexLayout file src
  either (Left . NE.head) Right (runP (pExpr <* pEnd) file toks)

runP :: P a -> FilePath -> [Spanned Token] -> Either (NE.NonEmpty Diagnostic) a
runP p file toks =
  case evalState (runParserT p file (TokStream toks)) [] of
    Left bundle -> Left (withHints (commandHints toks) (bundleToDiagnostics bundle))
    Right a -> Right a

-- | Give each hint to the first error at or after the line it names,
-- which is where the bracket the command took is missed; failing that,
-- to the last error.
withHints :: [(Int, Text)] -> NE.NonEmpty Diagnostic -> NE.NonEmpty Diagnostic
withHints hints ds = NE.fromList (zipWith attach [0 :: Int ..] (NE.toList ds))
  where
    lastIx = length ds - 1
    target l = case [i | (i, d) <- zip [0 ..] (NE.toList ds), diagLine d >= Just l] of
      (i : _) -> i
      [] -> lastIx
    attach i d = foldl (flip withNote) d [h | (l, h) <- hints, target l == i]
    diagLine d = case diagSpan d of
      Span start _ -> Just (line start)
      NoSpan -> Nothing

-- | A command string runs to the end of its line (spec 6.6), closing
-- brackets included, so a command written inside a call's brackets
-- takes the call's @)@ with it, and the parse fails somewhere after,
-- at a place that says nothing about why. When it fails, each command
-- with a closing bracket it never opened is named.
commandHints :: [Spanned Token] -> [(Int, Text)]
commandHints toks =
  [ ( l,
      "the command on line "
        <> T.pack (show l)
        <> " runs to the end of its line, so its closing '"
        <> T.singleton c
        <> "' was read as part of the command; to end it before the bracket, close it with braces: ${ ... }"
    )
  | Spanned (Span start _) (TCommand _ _ parts) <- toks,
    let l = line start,
    Just c <- [unopenedCloser (T.concat [t | Chunk _ t <- parts])]
  ]

-- | The first closing bracket that no opening one before it matches,
-- outside quotes.
--
-- >>> :set -XOverloadedStrings
-- >>> unopenedCloser "ls)"
-- Just ')'
-- >>> unopenedCloser "echo '(' \")\" $(date)"
-- Nothing
unopenedCloser :: Text -> Maybe Char
unopenedCloser = go [] Nothing . T.unpack
  where
    go _ _ [] = Nothing
    go open (Just q) (c : cs)
      | c == q = go open Nothing cs
      | otherwise = go open (Just q) cs
    go open Nothing (c : cs)
      | c `elem` ("'\"" :: String) = go open (Just c) cs
      | c `elem` ("([{" :: String) = go (c : open) Nothing cs
      | Just o <- lookup c [(')', '('), (']', '['), ('}', '{')] = case open of
          (o' : rest) | o' == o -> go rest Nothing cs
          _ -> Just c
      | otherwise = go open Nothing cs

bundleToDiagnostics :: ParseErrorBundle TokStream Void -> NE.NonEmpty Diagnostic
bundleToDiagnostics bundle = fmap toDiagnostic (bundleErrors bundle)
  where
    toDiagnostic err =
      let (_, posState) = reachOffset (errorOffset err) (bundlePosState bundle)
          pos = fromSourcePos (pstateSourcePos posState)
          msg = T.strip (T.pack (parseErrorTextPretty err))
       in mkDiagnostic ESyntaxUnexpectedToken StageSyntax (Span pos pos) msg

-- Token primitives ----------------------------------------------------------

-- | Match a token through the push-back buffer.
matchTok :: String -> (Token -> Maybe a) -> P (Spanned a)
matchTok lbl f = do
  pb <- lift get
  case pb of
    (Spanned sp t : ts) -> case f t of
      Just a -> lift (put ts) >> pure (Spanned sp a)
      Nothing -> failure Nothing (expectedLabel lbl)
    [] ->
      MP.token
        (\s -> Spanned (spannedSpan s) <$> f (spannedValue s))
        (expectedLabel lbl)
  where
    expectedLabel l = Set.singleton (Label (NE.fromList l))

-- | Peek without consuming; safe with the push-back buffer.
peekTok :: P (Maybe (Spanned Token))
peekTok = do
  pb <- lift get
  case pb of
    (t : _) -> pure (Just t)
    [] -> optional (lookAhead (MP.token Just Set.empty))

sym :: Token -> P Span
sym t = spannedSpan <$> matchTok (renderToken t) (\x -> if x == t then Just () else Nothing)

kw :: Keyword -> P Span
kw k = sym (TKw k)

op :: Op -> P Span
op o = sym (TOp o)

lowerId :: P (Spanned Text)
lowerId = matchTok "identifier" $ \t -> case t of
  TLowerId n -> Just n
  _ -> Nothing

upperId :: P (Spanned Text)
upperId = matchTok "type name" $ \t -> case t of
  TUpperId n -> Just n
  _ -> Nothing

-- | Identifier of either kind, for import specifiers.
identAny :: P (Spanned Text)
identAny = matchTok "identifier" $ \t -> case t of
  TLowerId n -> Just n
  TUpperId n -> Just n
  _ -> Nothing

-- | String literal without interpolation (import paths, field keys).
stringLit :: String -> P (Spanned Text)
stringLit lbl = matchTok lbl $ \t -> case t of
  TRawString s -> Just s
  TString ps -> chunksOnly ps
  _ -> Nothing
  where
    chunksOnly ps = T.concat <$> traverse chunkOf ps
    chunkOf (Chunk _ c) = Just c
    chunkOf _ = Nothing

-- | Close a type argument list: @>@, or split @>>@\/@>=@ by pushing
-- the remainder back.
closeAngle :: P Span
closeAngle = do
  Spanned sp r <- matchTok "'>'" $ \t -> case t of
    TOp OpGt -> Just Nothing
    TOp OpCompR -> Just (Just (TOp OpGt))
    TOp OpGe -> Just (Just TAssign)
    _ -> Nothing
  case r of
    Nothing -> pure sp
    Just t' -> lift (modify (Spanned sp t' :)) >> pure sp

-- | End of input, ensuring no push-back is pending.
pEnd :: P ()
pEnd = do
  pb <- lift get
  unless (null pb) (fail "unexpected trailing token")
  eof

terminator :: P ()
terminator = void (sym TNewline) <|> void (sym TSemi)

-- Module and declarations ----------------------------------------------------

pModule :: P Module
pModule = do
  items <- catMaybes <$> declarations
  pEnd
  pure
    ( Module
        (map fst items)
        (Set.fromList [n | (d, True) <- items, n <- declaredName d])
        (Set.fromList [n | (Decl _ (DCommand ns _ _), True) <- items, Spanned _ n <- ns])
    )
  where
    declaredName d = case declF d of
      DValue n _ _ _ -> [n]
      DFunction n _ _ _ _ _ -> [n]
      DTypeAlias n _ _ -> [n]
      DAccess n _ -> [n]
      -- An internal class keeps its methods internal with it.
      DClass n _ ms -> n : [m | ClassMethod _ (Spanned _ m) _ _ _ _ <- ms]
      _ -> []

    -- Top-level declarations, each ended by a terminator or the end of
    -- input. One with a syntax error is reported and skipped (spec
    -- 14.3), and parsing goes on at the next declaration.
    declarations = do
      skipMany terminator
      done <- atEndOfInput
      if done
        then pure []
        else do
          item <- withRecovery skipDecl (Just <$> pTopLevel <* endOfDecl)
          (item :) <$> declarations
    endOfDecl = void (lookAhead terminator) <|> pEnd
    atEndOfInput = (&&) <$> (null <$> lift get) <*> atEnd
    skipDecl err = do
      registerParseError err
      skipToNextDecl
      pure Nothing

-- | Skip what is left of a declaration with a syntax error: up to the
-- next token in column 1, which is where the next top-level
-- declaration starts. A closing bracket there still belongs to the
-- declaration being skipped. Inside a bracket that was never closed
-- there are no terminators left to go by (spec 6.5), so the column is
-- all there is. At least one token goes, so that parsing moves on.
skipToNextDecl :: P ()
skipToNextDecl = do
  lift (put [])
  TokStream ts <- getInput
  void (takeP Nothing (rest 1 (drop 1 ts)))
  where
    rest :: Int -> [Spanned Token] -> Int
    rest n (Spanned _ TNewline : next : _) | startsDecl next = n
    rest n (next : _) | startsDecl next = n
    rest n (_ : more) = rest (n + 1) more
    rest n [] = n
    startsDecl (Spanned (Span start _) t) =
      column start == 1 && t `notElem` [TRBrace, TRParen, TRBracket]
    startsDecl _ = False

-- | One top-level declaration and whether it carries @internal@.
-- @export@ and @internal@ are reserved words (spec 3.3), so a leading
-- marker is unambiguous: no lookahead, and the marker can never be a
-- declaration name.
pTopLevel :: P (Decl, Bool)
pTopLevel =
  choice
    [ (\d -> (d, False)) <$> pCommandDecl,
      (\d -> (d, False)) <$> pModuleWithin,
      do
        s <- kw KExport
        choice [pExportFrom s, pExportNamespace s, pExportCommand s, marked plain],
      do
        _ <- kw KInternal
        (\d -> (d, True)) <$> choice [pCommandDecl, fst <$> marked plain],
      plain
    ]
  where
    plain = (\d -> (d, False)) <$> pDecl

    -- An instance has no name for a marker to make public or internal
    -- (spec 4.6).
    marked p = do
      _ <- notFollowedBy (lookAhead (try instanceStart))
      p

    -- @export command { "go" } on e@ is the explicit form of a public
    -- command declaration; @export command { "go" } from "path"@
    -- re-exports command words (spec 5). The two share everything up
    -- to the word after the braces.
    pExportCommand s = do
      _ <- kw KCommand
      names <- pCommandNames
      choice
        [ do
            _ <- pOn
            e <- pExpr
            sch <- optional pSchema
            pure (Decl (s <> exprSpan (fromMaybe e sch)) (DCommand names e sch), False),
          do
            Spanned e path <- kw KFrom *> stringLit "export path"
            pure (Decl (s <> e) (DExportCommandsFrom names path), False)
        ]

    -- @export * as m from "path"@ (spec 5).
    pExportNamespace s = do
      _ <- op OpMul
      _ <- kw KAs
      Spanned _ alias <- lowerId
      Spanned e path <- kw KFrom *> stringLit "export path"
      pure (Decl (s <> e) (DExportNamespace alias path), False)

    -- @export { a, b } from "path"@ (spec 5).
    pExportFrom s = do
      _ <- sym TLBrace
      specs <- sepEndBy1 pImportSpec (sym TComma)
      _ <- sym TRBrace
      Spanned e path <- kw KFrom *> stringLit "export path"
      pure (Decl (s <> e) (DExportFrom specs path), False)

pDecl :: P Decl
pDecl = choice [pImport, pTypeAliasDecl, pAccessDecl, pClassDecl, pInstanceDecl, pValueOrFunction]

-- | @class name\<T: bound\> { methods }@ (spec 4.6). @class@ is a
-- contextual keyword like @access@: no declaration named @class@ is
-- followed by a lower-case word.
pClassDecl :: P Decl
pClassDecl = do
  _ <- try (lookAhead (contextual "class" *> lowerId))
  Spanned s () <- contextual "class"
  Spanned _ name <- lowerId
  _ <- op OpLt
  tp <- TypeParam <$> upperId <*> optional (sym TColon *> pBound)
  _ <- closeAngle
  _ <- sym TLBrace
  skipMany terminator
  ms <- sepEndBy pMethod (skipSome terminator)
  e <- sym TRBrace
  pure (Decl (s <> e) (DClass name tp ms))
  where
    -- A method is a signature, @m(a: T): R@, or written as a value,
    -- @m: Function\<T, R\>@, each with an optional default.
    pMethod = do
      n@(Spanned sp _) <- lowerId
      choice
        [ do
            _ <- sym TLParen
            ps <- pParamList
            _ <- sym TRParen
            _ <- sym TColon
            rt <- pType
            d <- optional (sym TAssign *> pExpr)
            pure (ClassMethod (sp <> maybe (stypeSpan rt) exprSpan d) n ps rt d Nothing),
          do
            _ <- sym TColon
            t <- pType
            d <- optional (sym TAssign *> pExpr)
            pure (valueMethod (sp <> maybe (stypeSpan t) exprSpan d) n t d)
        ]

-- | @instance [ns.]name\<Type\> { methods }@ (spec 4.6). Each method
-- is written as a function declaration is.
pInstanceDecl :: P Decl
pInstanceDecl = do
  _ <- try (lookAhead instanceStart)
  Spanned s () <- contextual "instance"
  tps <- pTypeParams
  q <- optional (try (lowerId <* sym TDot))
  cls <- lowerId
  _ <- op OpLt
  t <- pType
  _ <- closeAngle
  _ <- sym TLBrace
  skipMany terminator
  ds <- sepEndBy pValueOrFunction (skipSome terminator)
  e <- sym TRBrace
  pure (Decl (s <> e) (DInstance tps q cls t ds))

-- | What begins an instance declaration (spec 4.6): @instance@, its type
-- parameters if it has them, and the name of the class. A declaration
-- named @instance@ is followed by @(@, @=@, @:@ or @!!@ instead, after
-- its type parameters if it has them.
instanceStart :: P ()
instanceStart = void (contextual "instance" *> pTypeParams *> lowerId)

-- | A word that is a keyword only where it is read here.
contextual :: Text -> P (Spanned ())
contextual w = matchTok (T.unpack w) $ \t -> case t of
  TLowerId x | x == w -> Just ()
  _ -> Nothing

-- | A bound (spec 4.2): a lower-case word names a predicate or a
-- class, @m.ord@ a class of the module @m@ names, and anything else is
-- a type, since no type is written in lower case.
--
-- Several are joined with @+@ (@orderable + stringifiable@); the
-- elaborator says which of them may be.
pBound :: P SBound
pBound = do
  b <- one
  more <- many (op OpAdd *> one)
  pure (if null more then b else SBoundAll (b : more))
  where
    one =
      choice
        [ try (SBoundQualified <$> (lowerId <* sym TDot) <*> lowerId),
          try (SBoundNamed <$> lowerId <* notFollowedBy (sym TDot)),
          SBoundType <$> pType
        ]

-- | @command { "go", "gofmt" } on #golang:1.25@ (spec ch. 5).
pCommandDecl :: P Decl
pCommandDecl = do
  s <- kw KCommand
  names <- pCommandNames
  _ <- pOn
  e <- pExpr
  sch <- optional pSchema
  pure (Decl (s <> exprSpan (fromMaybe e sch)) (DCommand names e sch))

-- | @on@ is a contextual keyword: nothing else may stand in its
-- position, so it stays usable as an identifier everywhere else.
pOn :: P ()
pOn = void . matchTok "on" $ \t -> case t of
  TLowerId "on" -> Just ()
  _ -> Nothing

-- | @schema e@ after the environment of a command declaration (spec
-- 5). Like @on@, @schema@ is a keyword only here.
pSchema :: P Expr
pSchema = do
  void . matchTok "schema" $ \t -> case t of
    TLowerId "schema" -> Just ()
    _ -> Nothing
  pExpr

-- | @{ "go", "gofmt" }@. Every form that lists command words writes
-- them in braces, so a declaration, an import and a re-export read
-- alike. A bare list is the form before braces were required; it is
-- recognized only to say how to write it now.
pCommandNames :: P [Spanned Text]
pCommandNames = choice [braced, bare]
  where
    braced = do
      _ <- sym TLBrace
      names <- sepEndBy1 (stringLit "command name") (sym TComma)
      _ <- sym TRBrace
      pure names
    bare = do
      Spanned _ n <- lookAhead (stringLit "command name")
      fail ("command words are written in braces: command { \"" <> T.unpack n <> "\" }")

pImport :: P Decl
pImport = do
  s <- kw KImport
  choice
    [ -- @import command { "go" } from "path"@ (spec 5).
      do
        _ <- kw KCommand
        names <- pCommandNames
        Spanned e path <- pFromPath
        pure (Decl (s <> e) (DImportCommands names path)),
      do
        _ <- op OpMul
        _ <- kw KAs
        Spanned _ alias <- lowerId
        Spanned e path <- pFromPath
        pure (Decl (s <> e) (DImportNamespace alias path)),
      do
        _ <- sym TLBrace
        specs <- sepEndBy1 pImportSpec (sym TComma)
        _ <- sym TRBrace
        Spanned e path <- pFromPath
        pure (Decl (s <> e) (DImportNamed specs path))
    ]
  where
    pFromPath = kw KFrom *> stringLit "import path"

pImportSpec :: P ImportSpec
pImportSpec = do
  Spanned sp n <- identAny
  alias <- optional (kw KAs *> identAny)
  case alias of
    Just (Spanned sp2 a) -> do
      when (identKind n /= identKind a) $
        fail "renamed import must keep the identifier kind"
      pure (ImportSpec (sp <> sp2) n (Just a))
    Nothing -> pure (ImportSpec sp n Nothing)
  where
    identKind t = maybe False (\(c, _) -> c >= 'A' && c <= 'Z') (T.uncons t)

pTypeAliasDecl :: P Decl
pTypeAliasDecl = do
  s <- kw KType
  Spanned _ name <- upperId
  tps <- pTypeParams
  _ <- sym TAssign
  t <- pRefinedType
  pure (Decl (s <> stypeSpan t) (DTypeAlias name tps t))

-- | The type parameters a declaration binds (spec 4.2). A @\<@ after
-- the name of a declaration can begin nothing else, so no lookahead is
-- needed (spec 5). A bound follows a @:@: a lower-case word names a
-- predicate, since no type is written in lower case, and anything else
-- is a type.
pTypeParams :: P [TypeParam]
pTypeParams = option [] $ do
  _ <- op OpLt
  vs <- sepEndBy1 pTypeParam (sym TComma)
  _ <- closeAngle
  pure vs
  where
    pTypeParam = TypeParam <$> upperId <*> optional (sym TColon *> pBound)

pValueOrFunction :: P Decl
pValueOrFunction = do
  Spanned sp name <- lowerId
  choice
    [ do
        _ <- lookAhead (op OpLt)
        tps <- pTypeParams
        _ <- sym TLParen
        ps <- pParamList
        _ <- sym TRParen
        rt <- optional (sym TColon *> pRefinedType)
        w <- optional pWithin
        _ <- sym TAssign
        e <- pExpr
        pure (Decl (sp <> exprSpan e) (DFunction name tps ps rt w e)),
      do
        _ <- sym TLParen
        ps <- pParamList
        _ <- sym TRParen
        rt <- optional (sym TColon *> pRefinedType)
        w <- optional pWithin
        _ <- sym TAssign
        e <- pExpr
        pure (Decl (sp <> exprSpan e) (DFunction name [] ps rt w e)),
      do
        sec <- pSecrecy
        t <- optional (sym TColon *> pRefinedType)
        w <- optional pWithin
        _ <- sym TAssign
        e <- pExpr
        pure (Decl (sp <> exprSpan e) (DValueW name sec t w e))
    ]

-- | An access constraint, @within { field: value, ... }@ or
-- @within Name@ (spec 5). @within@ is a contextual keyword: where it
-- is read, no identifier can stand, so it stays usable as one
-- everywhere else (spec 3.3).
pWithin :: P AccessSpec
pWithin = snd <$> pWithinSpanned

pWithinSpanned :: P (Span, AccessSpec)
pWithinSpanned = do
  Spanned s () <- withinKw
  (end, w) <- pAccessBound
  pure (s <> end, w)

-- | An access bound (spec 5): one term, or terms joined by @&@.
pAccessBound :: P (Span, AccessSpec)
pAccessBound = do
  t <- term
  ts <- many (sym TAmp *> term)
  pure $ case ts of
    [] -> t
    _ -> (fst t <> fst (last ts), AccessAnd (map snd (t : ts)))
  where
    term = choice [pAccessBraces, pAccessRef]

-- | The braces of an access constraint, with the span they cover.
pAccessBraces :: P (Span, AccessSpec)
pAccessBraces = do
  open <- sym TLBrace
  fs <- sepEndBy field (sym TComma)
  close <- sym TRBrace
  pure (open <> close, AccessSpec (open <> close) fs)
  where
    field = do
      k <- lowerId
      _ <- sym TColon
      v <- pExpr
      pure (k, v)

-- | The name of an @access@ declaration, @Name@ or @ns.Name@.
pAccessRef :: P (Span, AccessSpec)
pAccessRef = do
  q <- optional (try (lowerId <* sym TDot))
  Spanned nsp n <- upperId
  let sp = maybe nsp (\(Spanned qsp _) -> qsp <> nsp) q
  pure (sp, AccessRef sp (spannedValue <$> q) n)

withinKw :: P (Spanned ())
withinKw = matchTok "within" $ \t -> case t of
  TLowerId "within" -> Just ()
  _ -> Nothing

-- | A module constraint (spec 5): @within@ at the start of a
-- declaration, followed by @{@, a type name or @ns.@, which no
-- declaration named @within@ can be.
pModuleWithin :: P Decl
pModuleWithin = do
  _ <- try (lookAhead (withinKw *> choice [() <$ sym TLBrace, () <$ upperId, () <$ (lowerId *> sym TDot)]))
  (sp, w) <- pWithinSpanned
  pure (Decl sp (DWithin w))

-- | @access Name = { ... }@, or any access bound (spec 5). @access@ is a contextual
-- keyword like @within@: no declaration named @access@ is followed by
-- a type name.
pAccessDecl :: P Decl
pAccessDecl = do
  _ <- try (lookAhead (accessKw *> upperId))
  Spanned s () <- accessKw
  Spanned _ name <- upperId
  _ <- sym TAssign
  (end, w) <- pAccessBound
  pure (Decl (s <> end) (DAccess name w))
  where
    accessKw = matchTok "access" $ \t -> case t of
      TLowerId "access" -> Just ()
      _ -> Nothing

-- | The optional @!!@ secret marker following a bound name (spec 6.10).
pSecrecy :: P Secrecy
pSecrecy = maybe Public (const Secret) <$> optional (sym TBangBang)

-- Parameters ------------------------------------------------------------------

pParamList :: P [Param]
pParamList = do
  ps <- sepEndBy pParam (sym TComma)
  validateParamOrder ps
  pure ps

pParam :: P Param
pParam =
  choice
    [ do
        s <- sym TDashDash
        Spanned sp n <- lowerId
        sec <- pSecrecy
        t <- optional (sym TColon *> pRefinedType)
        -- Without a default the parameter is required (spec 7.5).
        d <- optional (sym TAssign *> pExpr)
        let end = maybe (maybe sp stypeSpan t) exprSpan d
        pure (Param (s <> end) (PKeyword n sec t d)),
      do
        s <- sym TEllipsis
        Spanned sp n <- lowerId
        -- A variadic parameter cannot be marked !! (spec 6.1); reject
        -- it here rather than letting the marker parse and be ignored.
        marked <- optional (sym TBangBang)
        case marked of
          Just _ -> fail "a variadic parameter cannot be marked '!!'"
          Nothing -> pure ()
        t <- optional (sym TColon *> pType)
        case t of
          Just ty
            | not (isArrayForm ty) ->
                fail "variadic parameter type must have the form Array<T>"
          _ -> pure ()
        pure (Param (s <> maybe sp stypeSpan t) (PVariadic n t)),
      do
        Spanned sp n <- lowerId
        sec <- pSecrecy
        t <- optional (sym TColon *> pRefinedType)
        pure (Param (sp <> maybe sp stypeSpan t) (PPositional n sec t))
    ]
  where
    isArrayForm (SType _ (SArray _)) = True
    isArrayForm _ = False

-- | Enforce declaration order: positional*, variadic?, keyword*
-- (spec 6.1, by grammar).
validateParamOrder :: [Param] -> P ()
validateParamOrder = go (0 :: Int)
  where
    -- 0 = positionals, 1 = after variadic, 2 = keywords
    go _ [] = pure ()
    go st (Param _ f : rest) = case f of
      PPositional {}
        | st == 0 -> go 0 rest
        | otherwise -> fail "positional parameters must come first"
      PVariadic {}
        | st == 0 -> go 1 rest
        | otherwise -> fail "at most one variadic parameter, before keyword parameters"
      PKeyword {} -> go 2 rest

-- Types -------------------------------------------------------------------------

-- | A type, which is a union of one or more single types (spec 4.2).
-- A union of one member is that member, so nothing downstream sees an
-- 'SUnion' unless a @|@ was written.
pType :: P SType
pType = do
  t <- pSingleType
  ts <- many (sym TPipe *> pSingleType)
  pure $ case ts of
    [] -> t
    _ -> SType (stypeSpan t <> stypeSpan (last ts)) (SUnion (t : ts))

-- | The outermost type of an annotation or of a type alias, which
-- may carry a refinement, @T where e@, or @T where!! e@ for one that is
-- assumed (spec 4.7). @where@ is a
-- contextual keyword: no identifier can follow a type there. The
-- predicate is an expression, which ends where an expression does: at
-- a @)@, a @,@, a @=@, a @within@ or the end of the line.
pRefinedType :: P SType
pRefinedType = do
  t <- pType
  option t $ do
    _ <- contextual "where"
    r <- option Proved (Assumed <$ sym TBangBang)
    e <- pExpr
    pure (SType (stypeSpan t <> exprSpan e) (SRefined r t e))

pSingleType :: P SType
pSingleType = choice [pQualifiedNamed, pUnqualified]
  where
    -- Dispatches purely on the leading token (TLowerId vs TUpperId), so
    -- no other Type alternative can be mistaken for this one and no
    -- backtracking is needed (spec 4.2 QualifiedNamedType).
    pQualifiedNamed = do
      Spanned sp1 ns <- lowerId
      _ <- sym TDot
      Spanned sp2 name <- upperId
      (args, e) <- pTypeArgs
      pure (SType (sp1 <> maybe sp2 id e) (SNamed (Just ns) name args))

    pUnqualified = do
      Spanned sp name <- upperId
      case name of
        "Any" -> pure (SType sp SAny)
        "Number" -> pure (SType sp SNumber)
        "String" -> pure (SType sp SString)
        "Bool" -> pure (SType sp SBool)
        "Null" -> pure (SType sp SNull)
        "Void" -> pure (SType sp SVoid)
        "Environment" -> pure (SType sp SEnvironment)
        "Runnable" -> pure (SType sp SRunnable)
        "Array" -> pGeneric1 sp SArray
        "Map" -> pMap sp
        "AsyncHandle" -> pGeneric1 sp SAsyncHandle
        "Record" -> do
          _ <- op OpLt
          fields <- sepEndBy pRecordField (sym TComma)
          e <- closeAngle
          pure (SType (sp <> e) (SRecord fields))
        "Function" -> do
          _ <- op OpLt
          ts <- sepEndBy1 pType (sym TComma)
          e <- closeAngle
          pure (SType (sp <> e) (SFunction (init ts) (last ts)))
        _ -> do
          (args, e) <- pTypeArgs
          pure (SType (sp <> maybe sp id e) (SNamed Nothing name args))

    -- The type arguments of a named type, where the alias it refers to
    -- takes parameters (spec 4.2).
    pTypeArgs =
      option ([], Nothing) $ do
        _ <- op OpLt
        as <- sepEndBy1 pType (sym TComma)
        e <- closeAngle
        pure (as, Just e)

    -- A map names its key type and its value type (spec 4.2). One
    -- argument is the form maps had before keys were typed, and is
    -- told so.
    pMap sp = do
      _ <- op OpLt
      k <- pType
      comma <- option False (True <$ sym TComma)
      unless comma $
        fail "Map takes a key type and a value type: write Map<String, T> for a map with string keys"
      t <- pType
      _ <- optional (sym TComma)
      e <- closeAngle
      pure (SType (sp <> e) (SMap k t))

    pGeneric1 sp f = do
      _ <- op OpLt
      t <- pType
      _ <- optional (sym TComma)
      e <- closeAngle
      pure (SType (sp <> e) (f t))

-- | One field of a record type. A @?@ after the name makes the key
-- optional (spec 4.2); it qualifies the key, not the type.
pRecordField :: P (Spanned Text, Bool, SType)
pRecordField = do
  key <- lowerId <|> stringLit "field name"
  optional' <- option False (True <$ sym TQuestion)
  _ <- sym TColon
  t <- pType
  pure (key, optional', t)

-- Expressions ---------------------------------------------------------------------

-- | An expression: a binary-operator expression, optionally the
-- condition of @c ? a : b@ (spec 6.2). The conditional binds more
-- loosely than every binary operator, and the branch after @:@ is a
-- whole expression again, so it associates to the right.
pExpr :: P Expr
pExpr = do
  c <- pPipe
  option c $ do
    _ <- sym TQuestion
    a <- pExpr
    _ <- sym TColon
    b <- pExpr
    pure (Expr (exprSpan c <> exprSpan b) (ECond c a b))

operatorTable :: [[Operator P Expr]]
operatorTable =
  [ [binL OpMul, binL OpDiv],
    [binL OpAdd, binL OpSub],
    [binL OpEq, binL OpNe, binL OpLt, binL OpLe, binL OpGt, binL OpGe],
    [binL OpAnd],
    [binL OpOr]
  ]
  where
    binL o = InfixL (mkBin o <$ op o)
    mkBin o a b = Expr (exprSpan a <> exprSpan b) (EBin o a b)

-- | The application operators, below composition (spec 6.2).
pPipe :: P Expr
pPipe = directed OpPipeR OpPipeL pCompose

-- | The composition operators, below the operator table (spec 6.2).
pCompose :: P Expr
pCompose = directed OpCompR OpCompL (makeExprParser pUnary operatorTable)

-- | One level of a forward operator and its backward twin (spec 6.2):
-- the forward one associates to the left and the backward one to the
-- right, so each reads in the direction its arrow points, and the two
-- cannot be mixed without parentheses, as neither reading of
-- @x |> f <| y@ is the obvious one.
directed :: Op -> Op -> P Expr -> P Expr
directed fwd bwd operand = do
  x <- operand
  rest <- many $ do
    o <- getOffset
    d <- (fwd <$ op fwd) <|> (bwd <$ op bwd)
    y <- operand
    pure (o, d, y)
  case rest of
    [] -> pure x
    (_, d, _) : _
      | (o, _, _) : _ <- filter (\(_, d', _) -> d' /= d) rest ->
          parseError . FancyError o . Set.singleton . ErrorFail $
            "'" <> render fwd <> "' and '" <> render bwd <> "' associate in opposite directions and cannot be mixed without parentheses: parenthesize the part meant to go first"
      | d == fwd -> pure (foldl (\a (_, _, b) -> bin d a b) x rest)
      | otherwise ->
          let operands = x : [y | (_, _, y) <- rest]
           in pure (foldr1 (bin d) operands)
  where
    render = renderToken . TOp
    bin d a b = Expr (exprSpan a <> exprSpan b) (EBin d a b)

pUnary :: P Expr
pUnary =
  choice
    [ do
        s <- op OpNot
        e <- pUnary
        pure (Expr (s <> exprSpan e) (ENot e)),
      do
        s <- op OpSub
        e <- pUnary
        pure (Expr (s <> exprSpan e) (ENeg e)),
      do
        s <- kw KAsync
        e <- pUnary
        pure (Expr (s <> exprSpan e) (EAsync e)),
      do
        s <- kw KAwait
        e <- pUnary
        pure (Expr (s <> exprSpan e) (EAwait e)),
      pPostfix
    ]

pPostfix :: P Expr
pPostfix = pPrimary >>= loop
  where
    loop e =
      choice
        [ do
            _ <- sym TDot
            Spanned sp n <- lowerId
            loop (Expr (exprSpan e <> sp) (EDot e (Spanned sp n))),
          do
            _ <- sym TLBracket
            i <- pExpr
            s2 <- sym TRBracket
            loop (Expr (exprSpan e <> s2) (EIndex e i)),
          do
            _ <- sym TLParen
            as <- sepEndBy pArg (sym TComma)
            s2 <- sym TRParen
            loop (Expr (exprSpan e <> s2) (ECall e as)),
          pure e
        ]

pArg :: P Arg
pArg =
  choice
    [ try $ do
        Spanned sp n <- lowerId
        _ <- sym TAssign
        e <- pExpr
        pure (Arg (sp <> exprSpan e) (AKw n e)),
      (\e -> Arg (exprSpan e) (APos e)) <$> pExpr
    ]

pPrimary :: P Expr
pPrimary =
  choice
    [ pLiteral,
      pString,
      pEnvExpr,
      pCommandExpr,
      pVar,
      pParen,
      pArrayLit,
      pObjectLit,
      pLambda,
      pDoExpr,
      pIfExpr,
      pCaseExpr,
      pForExpr,
      pTryExpr
    ]

pLiteral :: P Expr
pLiteral = do
  Spanned sp f <- matchTok "literal" $ \t -> case t of
    TNull -> Just ENull
    TBool b -> Just (EBool b)
    TNumber n -> Just (ENumber n)
    _ -> Nothing
  pure (Expr sp f)

pString :: P Expr
pString = do
  Spanned sp raw <- matchTok "string" $ \t -> case t of
    TRawString s -> Just (Left s)
    TString ps -> Just (Right ps)
    _ -> Nothing
  f <- case raw of
    Left s -> pure (EString [TPChunk sp s])
    Right ps -> EString <$> traverse convertPart ps
  pure (Expr sp f)

convertPart :: StrPart -> P TextPart
convertPart (Chunk sp c) = pure (TPChunk sp c)
convertPart (Interp toks) = TPInterp <$> subExpr "<interpolation>" toks
convertPart (RawInterp toks) = TPRaw <$> subExpr "<interpolation>" toks

-- | Parse a captured nested token stream as a full expression.
subExpr :: String -> [Spanned Token] -> P Expr
subExpr name toks =
  case evalState (runParserT (pExpr <* pEnd) name (TokStream toks)) [] of
    Right e -> pure e
    Left bundle ->
      fail (T.unpack (T.strip (T.pack (parseErrorTextPretty (NE.head (bundleErrors bundle))))))

pVar :: P Expr
pVar = do
  Spanned sp n <- lowerId
  pure (Expr sp (EVar n))

pParen :: P Expr
pParen = do
  s1 <- sym TLParen
  e <- pExpr
  s2 <- sym TRParen
  pure (Expr (s1 <> s2) (exprF e))

pArrayLit :: P Expr
pArrayLit = do
  s1 <- sym TLBracket
  es <- sepEndBy pExpr (sym TComma)
  s2 <- sym TRBracket
  pure (Expr (s1 <> s2) (EArray es))

pObjectLit :: P Expr
pObjectLit = do
  s1 <- sym TLBrace
  kvs <- sepEndBy pKeyValue (sym TComma)
  s2 <- sym TRBrace
  pure (Expr (s1 <> s2) (EObject kvs))
  where
    pKeyValue = do
      key <- lowerId <|> stringLit "object key"
      _ <- sym TColon
      v <- pExpr
      pure (key, v)

pLambda :: P Expr
pLambda = do
  s <- sym TBackslash
  -- A lambda may declare type parameters, as a function declaration
  -- does (spec 6.1): `\<T>(x: T): T -> x`.
  tps <- pTypeParams
  _ <- sym TLParen
  ps <- pParamList
  _ <- sym TRParen
  rt <- optional (sym TColon *> pType)
  _ <- sym TArrow
  body <- pExpr
  pure (Expr (s <> exprSpan body) (ELambda tps ps rt body))

pEnvExpr :: P Expr
pEnvExpr = do
  Spanned sp h <- matchTok "environment expression" $ \t -> case t of
    TEnvHead n -> Just n
    _ -> Nothing
  (as, sp1) <- adjacentList sp TLParen TRParen pArg
  (os, sp2) <- adjacentList sp1 TLBrace TRBrace pRunOption
  pure (Expr sp2 (EEnv h as os))
  where
    adjacent (Span _ e) (Span s _) = e == s
    adjacent _ _ = False

    -- A list opened immediately after what precedes it (spec 6.7): one
    -- opened after whitespace is not part of the environment expression.
    adjacentList :: Span -> Token -> Token -> P a -> P (Maybe [a], Span)
    adjacentList prev open close item = do
      nxt <- peekTok
      case nxt of
        Just (Spanned sp' t)
          | t == open && adjacent prev sp' -> do
              _ <- sym open
              xs <- sepEndBy item (sym TComma)
              e <- sym close
              pure (Just xs, prev <> e)
        _ -> pure (Nothing, prev)

    -- A run option @name: value@, carried as the keyword argument of
    -- the @runnable@ call the braces stand for.
    pRunOption = do
      Spanned ksp k <- lowerId
      _ <- sym TColon
      v <- pExpr
      pure (Arg (ksp <> exprSpan v) (AKw k v))

pCommandExpr :: P Expr
pCommandExpr = do
  Spanned sp (stream, envToks, parts) <- matchTok "command" $ \t -> case t of
    TCommand s env ps -> Just (s, env, ps)
    TBracedCommand s env ps -> Just (s, env, ps)
    _ -> Nothing
  env <- traverse (subExpr "<command environment>") envToks
  ps <- traverse convertPart parts
  pure (Expr sp (ECommand stream env ps))

pDoExpr :: P Expr
pDoExpr = do
  s <- kw KDo
  b <- pBlock
  pure (Expr (s <> blockSpan b) (EDo b))

-- | @if@, with or without @else@ (spec 6.4).
pIfExpr :: P Expr
pIfExpr = do
  s <- kw KIf
  _ <- sym TLParen
  c <- pExpr
  _ <- sym TRParen
  thenB <- pBlock
  -- Inside a `case` block an `else ->` opens the else arm and does not
  -- continue this `if` (spec 6.4); anything else commits to a block,
  -- so a parse error inside it is reported where it occurs.
  elseB <- optional (try (kw KElse <* notFollowedBy (sym TArrow)) *> pBlock)
  pure (Expr (s <> blockSpan (fromMaybe thenB elseB)) (EIf c thenB elseB))

-- | @case@ (spec 6.4). The scrutinee is optional: without it the arm
-- heads are conditions rather than values to compare against.
--
-- Arms are newline- or @;@-terminated, but the terminator before an
-- @else@ arm is optional, because the layout pass drops a newline
-- that precedes a line-leading @else@ (spec 6.5). 'pIfHead' gives up
-- that @else@ when a @->@ follows it, so an arm body ending in an
-- @if@ does not swallow the @else@ arm.
pCaseExpr :: P Expr
pCaseExpr = do
  s <- kw KCase
  scrut <- optional (sym TLParen *> pExpr <* sym TRParen)
  _ <- sym TLBrace
  skipMany terminator
  arms <- many (pCaseArm <* skipMany terminator)
  e <- sym TRBrace
  pure (Expr (s <> e) (ECase scrut arms))

-- | One arm. The head kind is decided by the leading token alone
-- (spec 6.4): an @upper_id@ begins a type head, and nothing else can,
-- because no expression begins with one. A type head is a single type,
-- never a union: alternatives in one arm are written with @,@.
pCaseArm :: P CaseArm
pCaseArm = do
  (hsp, heads) <-
    choice
      [ (\sp -> (sp, Nothing)) <$> try (kw KElse <* lookAhead (sym TArrow)),
        do
          _ <- lookAhead upperId
          ts <- sepBy1 pSingleType (sym TComma)
          pure (foldr1 (<>) (map stypeSpan ts), Just (TypeHeads ts)),
        do
          hs <- sepBy1 pExpr (sym TComma)
          pure (foldr1 (<>) (map exprSpan hs), Just (ValueHeads hs))
      ]
  _ <- sym TArrow
  body <- pExpr
  pure (CaseArm (hsp <> exprSpan body) heads body)

pForExpr :: P Expr
pForExpr = do
  s <- kw KFor
  _ <- sym TLParen
  x <- lowerId
  _ <- sym TColon
  xs <- pExpr
  _ <- sym TRParen
  b <- pBlock
  pure (Expr (s <> blockSpan b) (EFor x xs b))

pTryExpr :: P Expr
pTryExpr = do
  s <- kw KTry
  body <- pBlock
  choice
    [ do
        _ <- kw KCatch
        _ <- sym TLParen
        n <- lowerId
        _ <- sym TRParen
        h <- pBlock
        fin <- optional (kw KFinally *> pBlock)
        let end = maybe (blockSpan h) blockSpan fin
        pure (Expr (s <> end) (ETry body (Just (n, h)) fin)),
      do
        _ <- kw KFinally
        fin <- pBlock
        pure (Expr (s <> blockSpan fin) (ETry body Nothing (Just fin)))
    ]

-- Blocks and statements --------------------------------------------------------------

pBlock :: P Block
pBlock = do
  s1 <- sym TLBrace
  skipMany terminator
  stmts <- sepEndBy pStmt (skipSome terminator)
  s2 <- sym TRBrace
  pure (Block (s1 <> s2) stmts)

pStmt :: P Stmt
pStmt =
  choice
    [ -- @return@ stays reserved so that a program written as in
      -- another language is told what to write instead (spec 6.5).
      do
        o <- getOffset
        _ <- kw KReturn
        parseError . FancyError o . Set.singleton $
          ErrorFail "Lask has no return: the value of a block is its last statement; choose between values with if/else, case, or c ? a : b",
      try pBindStmt,
      try pFunctionStmt,
      (\e -> Stmt (exprSpan e) (SExpr e)) <$> pExpr
    ]

-- | A function declared in a block, @g(x) = x + 1@ (spec 6.5), in the
-- shape of a @FunctionDecl@ without an access constraint. No
-- expression statement is followed by @=@, so what begins as a call
-- and reaches one is a declaration.
pFunctionStmt :: P Stmt
pFunctionStmt = do
  Spanned sp n <- lowerId
  tps <- pTypeParams
  _ <- sym TLParen
  ps <- pParamList
  _ <- sym TRParen
  rt <- optional (sym TColon *> pRefinedType)
  _ <- sym TAssign
  e <- pExpr
  pure (Stmt (sp <> exprSpan e) (SFunDecl n tps ps rt e))

-- | A binding, optionally annotated, in the same shape as a
-- @ValueDecl@ (spec 5, 6.5): the @!!@ marker attaches to the name and
-- the annotation follows it.
pBindStmt :: P Stmt
pBindStmt = do
  Spanned sp n <- lowerId
  sec <- pSecrecy
  ann <- optional (sym TColon *> pRefinedType)
  _ <- sym TAssign
  e <- pExpr
  pure (Stmt (sp <> exprSpan e) (SBind n sec ann e))
