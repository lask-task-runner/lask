{-# LANGUAGE OverloadedStrings #-}

-- | Navigation: go to definition, find references and rename.
--
-- All three stand on one question: what does the word at a position of
-- a module stand for. It is answered as the checker answers it (spec
-- 7.2): a local binding visible there first, then the scope of the
-- module, a qualified name (@tools.node.env@, @access.Hermetic@)
-- through the namespaces it is written with, one module after the
-- next. The answer is a 'Symbol'; definition goes to where the symbol
-- is declared, references are the words of every module of the
-- program that stand for the same symbol, and rename rewrites those of
-- them the project owns.
module Language.LSP.Lask.Navigation
  ( Target (..),
    Symbol (..),
    symbolAt,
    definitionAt,
    referencesAt,
    prepareRenameAt,
    renameAt,
  )
where

import Data.List (isPrefixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask (EditorCache, Partial (..), compileTextPartial)
import Language.Lask.Builtins.Names (reservedIdentifiers)
import Language.Lask.Elaborate (CommandUse (..), CoreProgram (..))
import Language.Lask.Lexer (lexTokens)
import qualified Language.Lask.Lexer.Token as Tok
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Module.Resolve (GlobalScope (..), TypeTarget (..), ValueTarget (..))
import qualified Language.Lask.Span as S
import qualified Language.Lask.Syntax.AST as AST
import Language.Lask.Syntax.Scope (localBindingSites, localBindingsAt)
import System.FilePath (isRelative, normalise, splitDirectories, (</>))

-- | A place in a module: the file, its text, and a span in it.
data Target = Target
  { targetPath :: FilePath,
    targetSource :: Text,
    targetSpan :: S.Span
  }
  deriving (Show, Eq)

-- | What a word stands for. Every path is normalised.
data Symbol
  = -- | A top-level declaration: a value, a function, a type alias, an
    -- access constraint, a class or a method of one, by the module
    -- that declares it and its name there.
    Top FilePath Text
  | -- | A local binding, by its module and the span of its name.
    Local FilePath S.Span
  | -- | A namespace, by the module that binds it and the name it binds.
    Namespace FilePath Text
  | -- | A module, named by the path of an import.
    Module FilePath
  | -- | A command word, by the module whose command declaration
    -- registers it.
    Command FilePath Text
  deriving (Show, Eq, Ord)

-- | A word of a module and what it stands for.
data Occurrence = Occurrence
  { occModule :: View,
    occSpan :: S.Span,
    occText :: Text,
    occSymbol :: Symbol
  }

-- | A module as navigation reads it.
data View = View
  { viewKey :: FilePath,
    viewModule :: LoadedModule,
    -- | Each token, its own nested ones included, with the tokens
    -- before it (nearest first) and after it.
    viewTokens :: [([Tok.Spanned Tok.Token], Tok.Spanned Tok.Token, [Tok.Spanned Tok.Token])],
    -- | The span of the name of each local binding.
    viewSites :: Map.Map S.Span Text
  }

-- | The program a document belongs to, as navigation needs it.
data Nav = Nav
  { navPath :: FilePath,
    navProgram :: Program,
    navScopes :: Map.Map FilePath GlobalScope,
    navCore :: Maybe CoreProgram,
    navViews :: Map.Map FilePath View
  }

loadNav :: EditorCache -> FilePath -> Text -> IO (Maybe Nav)
loadNav cache path src = do
  p <- compileTextPartial cache path src
  pure $ do
    prog <- partialProgram p
    pure
      Nav
        { navPath = path,
          navProgram = prog,
          navScopes = Map.mapKeys normalise (partialScopes p),
          navCore = partialCore p,
          navViews = Map.fromList [(normalise k, viewOf k lm) | (k, lm) <- Map.toList (progModules prog)]
        }

viewOf :: FilePath -> LoadedModule -> View
viewOf key lm =
  View
    { viewKey = normalise key,
      viewModule = lm,
      viewTokens = zip3 (scanl (flip (:)) [] toks) toks (drop 1 (tails' toks)),
      viewSites =
        Map.fromList
          [ (nameSpan toks sp n, n)
          | (n, sp) <- localBindingSites (lmModule lm)
          ]
    }
  where
    toks = either (const []) (concatMap flatten) (lexTokens (lmPath lm) (lmSource lm))
    tails' xs = xs : case xs of
      [] -> []
      (_ : rest) -> tails' rest

-- | A token followed by the tokens written inside it: the environment
-- of a command (@$[tools.node.env()]@) and the holes of a string or a
-- command (@#{access.github_api}@).
flatten :: Tok.Spanned Tok.Token -> [Tok.Spanned Tok.Token]
flatten tk@(Tok.Spanned _ t) =
  tk : case t of
    Tok.TString ps -> parts ps
    Tok.TCommand _ env ps -> maybe [] (concatMap flatten) env <> parts ps
    Tok.TBracedCommand _ env ps -> maybe [] (concatMap flatten) env <> parts ps
    _ -> []
  where
    parts = concatMap part
    part (Tok.Interp ts) = concatMap flatten ts
    part (Tok.RawInterp ts) = concatMap flatten ts
    part (Tok.Chunk _ _) = []

-- | The span of a name where a declaration or a binding writes it: its
-- first occurrence in the span, past any marker or keyword before it.
nameSpan :: [Tok.Spanned Tok.Token] -> S.Span -> Text -> S.Span
nameSpan toks sp name =
  case [tsp | Tok.Spanned tsp t <- toks, nameText t == Just name, inside tsp sp] of
    (nsp : _) -> nsp
    [] -> sp

nameText :: Tok.Token -> Maybe Text
nameText (Tok.TLowerId n) = Just n
nameText (Tok.TUpperId n) = Just n
nameText _ = Nothing

inside :: S.Span -> S.Span -> Bool
inside (S.Span a b) (S.Span s e) = s <= a && b <= e
inside _ _ = False

spanStart :: S.Span -> Maybe S.Position
spanStart (S.Span s _) = Just s
spanStart S.NoSpan = Nothing

-- Resolution ------------------------------------------------------------------

-- | The occurrence at a 1-based line and column of the document, the
-- column counted in characters: the word under the cursor, or the
-- name that ends right at it, as when the cursor is just past a name.
occurrenceAt :: Nav -> Int -> Int -> Maybe Occurrence
occurrenceAt nav line col = do
  v <- Map.lookup (normalise (navPath nav)) (navViews nav)
  listToMaybe $
    [o | o <- commandOccurrences nav v, covers (occSpan o) || endsAt (occSpan o)]
      <> mapMaybe (resolveToken nav v) [z | z@(_, Tok.Spanned sp t, _) <- viewTokens v, isJust (nameText t), covers sp]
      <> mapMaybe (resolveToken nav v) [z | z@(_, Tok.Spanned sp t, _) <- viewTokens v, isJust (nameText t), endsAt sp]
      <> mapMaybe (resolveToken nav v) [z | z@(_, Tok.Spanned sp _, _) <- viewTokens v, covers sp]
  where
    pos = (line, col)
    covers (S.Span (S.Position _ l1 c1) (S.Position _ l2 c2)) = (l1, c1) <= pos && pos < (l2, c2)
    covers S.NoSpan = False
    endsAt (S.Span _ (S.Position _ l2 c2)) = (l2, c2) == pos
    endsAt S.NoSpan = False

-- | What a token of a module stands for, if anything.
resolveToken :: Nav -> View -> ([Tok.Spanned Tok.Token], Tok.Spanned Tok.Token, [Tok.Spanned Tok.Token]) -> Maybe Occurrence
resolveToken nav v (before, Tok.Spanned sp t, after) = Occurrence v sp text <$> symbol
  where
    key = viewKey v
    lm = viewModule v
    decls = AST.moduleDecls (lmModule lm)
    text = case t of
      Tok.TString _ -> ""
      Tok.TRawString _ -> ""
      _ -> maybe "" id (nameText t)

    symbol = case t of
      Tok.TString _ -> importedModule
      Tok.TRawString _ -> importedModule
      _ | Just n <- nameText t -> named n
      _ -> Nothing

    -- The path of an import or a re-export.
    importedModule =
      listToMaybe
        [ Module (normalise k)
        | AST.Decl dsp f <- decls,
          inside sp dsp,
          imported <- importPath f,
          k <- maybeToList (Map.lookup imported (lmImportKeys lm))
        ]

    named n
      | Just site <- Map.lookup sp (viewSites v), site == n = Just (Local key sp)
      | Just r <- inImport n = r
      | not (null quals) = qualified n
      | isKey = Nothing
      | Just b <- local n = Just b
      | otherwise = inScope key n

    -- A name an import or a re-export writes: the name imported
    -- stands for the declaration in the module it comes from, the
    -- name it is bound to for that declaration too, and the name of a
    -- namespace for the namespace.
    inImport n =
      listToMaybe
        [ case f of
            AST.DImportNamespace _ _ -> Just (Namespace key n)
            AST.DExportNamespace _ _ -> Just (Namespace key n)
            _ -> case Map.lookup imported (lmImportKeys lm) of
              Just k | Just s <- inScope (normalise k) n -> Just s
              _ -> inScope key n
        | AST.Decl dsp f <- decls,
          inside sp dsp,
          imported <- importPath f
        ]

    quals = qualifiers before
    qualified n = do
      -- A local binding is no namespace.
      case quals of
        (q : _) | isJust (local q) -> Nothing
        _ -> Just ()
      m <- foldl (\acc q -> acc >>= namespaceIn q) (Just key) quals
      inScope m n

    namespaceIn q k = normalise <$> (Map.lookup k (navScopes nav) >>= Map.lookup q . gsNamespaces)

    -- What a name is in a module's scope. A name before a dot is a
    -- namespace when it can be one.
    inScope k n = do
      gs <- Map.lookup k (navScopes nav)
      case () of
        _
          | dotted, Map.member n (gsNamespaces gs) -> Just (Namespace (namespaceOwner k n) n)
          | Just (VTopLevel d dn) <- Map.lookup n (gsValues gs) -> Just (Top (normalise d) dn)
          | Just (TAlias d dn) <- Map.lookup n (gsTypes gs) -> Just (Top (normalise d) dn)
          | Map.member n (gsNamespaces gs) -> Just (Namespace (namespaceOwner k n) n)
          | otherwise -> Nothing

    dotted = case after of
      (Tok.Spanned _ Tok.TDot : _) -> True
      _ -> False

    local n = do
      start <- spanStart sp
      (_, bsp) <- listToMaybe [b | b@(bn, _) <- localBindingsAt (lmPath lm) (lmModule lm) start, bn == n]
      let toks = [tk | (_, tk, _) <- viewTokens v]
      Just (Local key (nameSpan toks bsp n))

    -- The key of a record or of a type's field, a keyword argument, or
    -- an option of an environment: words that name no binding.
    isKey = case (map Tok.spannedValue before, map Tok.spannedValue after) of
      (p : _, Tok.TColon : _) -> opensKey p
      (p : _, Tok.TQuestion : Tok.TColon : _) -> opensKey p
      (p : _, Tok.TAssign : _) -> p `elem` [Tok.TLParen, Tok.TComma]
      _ -> False
    opensKey p = p `elem` [Tok.TLBrace, Tok.TComma, Tok.TNewline, Tok.TOp Tok.OpLt]

-- | The module that binds a namespace a module sees: the module itself
-- binds every namespace in its scope.
namespaceOwner :: FilePath -> Text -> FilePath
namespaceOwner k _ = normalise k

-- | The namespaces a name is qualified with, outermost first: @a.b.@
-- before it, written with nothing between.
qualifiers :: [Tok.Spanned Tok.Token] -> [Text]
qualifiers (Tok.Spanned dsp Tok.TDot : Tok.Spanned qsp (Tok.TLowerId q) : rest)
  | adjacent qsp dsp = qualifiers rest <> [q]
  where
    adjacent (S.Span _ e) (S.Span s _) = e == s
    adjacent _ _ = False
qualifiers _ = []

importPath :: AST.DeclF -> [Text]
importPath f = case f of
  AST.DImportNamed _ i -> [i]
  AST.DImportNamespace _ i -> [i]
  AST.DExportFrom _ i -> [i]
  AST.DExportNamespace _ i -> [i]
  AST.DImportCommands _ i -> [i]
  AST.DExportCommandsFrom _ i -> [i]
  _ -> []

-- | The command words of a module: those that gave a command string
-- its environment (spec 10.9), and those a command declaration or an
-- import of command words writes.
commandOccurrences :: Nav -> View -> [Occurrence]
commandOccurrences nav v =
  [ Occurrence v sp w (Command declarer w)
  | (sp, w) <- used <> written,
    declarer <- maybeToList (commandDeclarer nav (viewKey v) w)
  ]
  where
    lm = viewModule v
    inThis (S.Span (S.Position f _ _) _) = normalise f == viewKey v
    inThis S.NoSpan = False
    used =
      [ (sp, w)
      | core <- maybeToList (navCore nav),
        cu <- cpCommandUses core,
        Tok.Spanned sp w <- cuWords cu,
        inThis sp
      ]
    written =
      [ (sp, w)
      | AST.Decl _ f <- AST.moduleDecls (lmModule lm),
        Tok.Spanned sp w <- commandWords f
      ]

commandWords :: AST.DeclF -> [Tok.Spanned Text]
commandWords f = case f of
  AST.DCommand ns _ _ -> ns
  AST.DImportCommands ns _ -> ns
  AST.DExportCommandsFrom ns _ -> ns
  _ -> []

-- | The module whose command declaration registers a word, followed
-- from a module through the imports of command words that bring it.
commandDeclarer :: Nav -> FilePath -> Text -> Maybe FilePath
commandDeclarer nav = go []
  where
    go seen key w
      | key `elem` seen = Nothing
      | otherwise = do
          v <- Map.lookup key (navViews nav)
          let lm = viewModule v
              decls = AST.moduleDecls (lmModule lm)
          listToMaybe $
            [key | AST.Decl _ (AST.DCommand ns _ _) <- decls, w `elem` map Tok.spannedValue ns]
              <> [ d
                 | AST.Decl _ f <- decls,
                   (ns, i) <- case f of
                     AST.DImportCommands ns i -> [(ns, i)]
                     AST.DExportCommandsFrom ns i -> [(ns, i)]
                     _ -> [],
                   w `elem` map Tok.spannedValue ns,
                   next <- maybeToList (Map.lookup i (lmImportKeys lm)),
                   d <- maybeToList (go (key : seen) (normalise next) w)
                 ]

-- | What the word at a 1-based line and column of a document stands
-- for, with the program it was resolved in.
symbolAt :: EditorCache -> FilePath -> Text -> Int -> Int -> IO (Maybe (Symbol, Program, Maybe CoreProgram))
symbolAt cache path src line col = do
  mnav <- loadNav cache path src
  pure $ do
    nav <- mnav
    o <- occurrenceAt nav line col
    pure (occSymbol o, navProgram nav, navCore nav)

-- Definition ------------------------------------------------------------------

-- | Where what is at a 1-based line and column of a document is
-- declared, the column counted in characters.
definitionAt :: EditorCache -> FilePath -> Text -> Int -> Int -> IO [Target]
definitionAt cache path src line col = do
  mnav <- loadNav cache path src
  pure $ case mnav of
    Nothing -> []
    Just nav -> maybe [] (declaration nav . occSymbol) (occurrenceAt nav line col)

declaration :: Nav -> Symbol -> [Target]
declaration nav sym = case sym of
  Top k n -> maybeToList (topDeclaration nav k n)
  Local k sp -> [Target (lmPath lm) (lmSource lm) sp | lm <- viewModuleAt k]
  -- A namespace is where its module is.
  Namespace k n ->
    [ moduleStart m
    | gs <- maybeToList (Map.lookup k (navScopes nav)),
      m <- maybeToList (Map.lookup n (gsNamespaces gs))
    ]
  Module k -> [moduleStart k]
  Command k w ->
    take 1
      [ Target (lmPath lm) (lmSource lm) sp
      | lm <- viewModuleAt k,
        AST.Decl _ (AST.DCommand ns _ _) <- AST.moduleDecls (lmModule lm),
        Tok.Spanned sp w' <- ns,
        w' == w
      ]
  where
    viewModuleAt k = viewModule <$> maybeToList (Map.lookup (normalise k) (navViews nav))
    moduleStart k = case viewModuleAt k of
      (lm : _) -> let p = S.Position (lmPath lm) 1 1 in Target (lmPath lm) (lmSource lm) (S.Span p p)
      [] -> let p = S.Position k 1 1 in Target k "" (S.Span p p)

-- | The name of a top-level declaration where its module writes it.
topDeclaration :: Nav -> FilePath -> Text -> Maybe Target
topDeclaration nav k name = do
  v <- Map.lookup (normalise k) (navViews nav)
  let lm = viewModule v
      toks = [tk | (_, tk, _) <- viewTokens v]
      decls = AST.moduleDecls (lmModule lm)
  listToMaybe $
    [ Target (lmPath lm) (lmSource lm) (nameSpan toks sp name)
    | AST.Decl sp f <- decls,
      declares f
    ]
      <> [ Target (lmPath lm) (lmSource lm) msp
         | AST.Decl _ (AST.DClass _ _ ms) <- decls,
           AST.ClassMethod {AST.cmName = Tok.Spanned msp m} <- ms,
           m == name
         ]
  where
    declares f = case f of
      AST.DValue n _ _ _ -> n == name
      AST.DFunction n _ _ _ _ _ -> n == name
      AST.DTypeAlias n _ _ -> n == name
      AST.DAccess n _ -> n == name
      AST.DClass n _ _ -> n == name
      _ -> False

-- References ------------------------------------------------------------------

-- | Every word of the program that stands for what is at a position,
-- the declaration included when asked for.
referencesAt :: EditorCache -> FilePath -> Text -> Int -> Int -> Bool -> IO [Target]
referencesAt cache path src line col withDeclaration = do
  mnav <- loadNav cache path src
  pure $ case mnav of
    Nothing -> []
    Just nav -> case occurrenceAt nav line col of
      Nothing -> []
      Just o ->
        let decl = declaration nav (occSymbol o)
            refs = map toTarget (occurrencesOf nav (occSymbol o))
         in nub $
              (if withDeclaration then decl else [])
                <> [r | r <- refs, withDeclaration || r `notElem` decl]

toTarget :: Occurrence -> Target
toTarget o = let lm = viewModule (occModule o) in Target (lmPath lm) (lmSource lm) (occSpan o)

-- | The words of the program that stand for a symbol, in module and
-- source order. Only the words that can: a local binding is seen only
-- in its module, and a declaration only under its name or a name an
-- import gives it.
occurrencesOf :: Nav -> Symbol -> [Occurrence]
occurrencesOf nav sym = case sym of
  Local k _ -> inModules [k] (const [localName])
  Command _ w -> [o | v <- Map.elems (navViews nav), o <- commandOccurrences nav v, occSymbol o == sym, occText o == w]
  Top _ n -> inModules (Map.keys (navViews nav)) (\v -> n : aliases v n)
  Namespace _ n -> inModules (Map.keys (navViews nav)) (const [n])
  Module k ->
    [ o
    | v <- Map.elems (navViews nav),
      o <- mapMaybe (resolveToken nav v) [z | z@(_, Tok.Spanned _ t, _) <- viewTokens v, isString t],
      occSymbol o == Module k
    ]
  where
    localName = case sym of
      Local k sp -> maybe "" id (Map.lookup k (navViews nav) >>= Map.lookup sp . viewSites)
      _ -> ""
    isString (Tok.TString _) = True
    isString (Tok.TRawString _) = True
    isString _ = False
    inModules keys names =
      [ o
      | k <- keys,
        v <- maybeToList (Map.lookup k (navViews nav)),
        let ns = Set.fromList (names v),
        o <-
          mapMaybe
            (resolveToken nav v)
            [z | z@(_, Tok.Spanned _ t, _) <- viewTokens v, Just n <- [nameText t], n `Set.member` ns],
        occSymbol o == sym
      ]
    -- The names a module's imports bind a name to.
    aliases v n =
      [ a
      | AST.Decl _ f <- AST.moduleDecls (lmModule (viewModule v)),
        specs <- case f of
          AST.DImportNamed ss _ -> [ss]
          AST.DExportFrom ss _ -> [ss]
          _ -> [],
        AST.ImportSpec _ n' (Just a) <- specs,
        n' == n
      ]

-- Rename ----------------------------------------------------------------------

-- | The word a rename at a position would rewrite, and its text, when
-- it can be renamed: a local binding, a namespace, or a declaration of
-- the project's own. A dependency is read-only, and a module and a
-- command word are not names of the program to rename.
prepareRenameAt :: EditorCache -> FilePath -> Text -> Int -> Int -> IO (Either Text (S.Span, Text))
prepareRenameAt cache path src line col = do
  mnav <- loadNav cache path src
  pure $ do
    nav <- maybe (Left "The document does not load.") Right mnav
    o <- maybe (Left "There is no name here.") Right (occurrenceAt nav line col)
    _ <- renamable nav o
    pure (occSpan o, occText o)

renamable :: Nav -> Occurrence -> Either Text Text
renamable nav o = case occSymbol o of
  Module _ -> Left "A module is renamed by renaming its file."
  Command _ _ -> Left "A command word names the program it runs, and cannot be renamed."
  Local k sp | keywordParameter k sp -> Left "A keyword parameter is written by its callers and on the command line; it cannot be renamed here."
  sym -> do
    let old = symbolName nav sym
    if occText o /= old
      then Left ("'" <> occText o <> "' is the name an import gives '" <> old <> "'; rename it there.")
      else Right ()
    -- A namespace is bound where it is imported, not in its module.
    let declaredIn = case sym of
          Namespace k _ -> [k]
          _ -> map targetPath (declaration nav sym)
    if any (inDependency nav) declaredIn
      then Left ("'" <> old <> "' is declared in a dependency, which is read-only.")
      else Right old

  where
    -- `--name`: the name follows the dashes.
    keywordParameter k sp =
      or
        [ True
        | v <- maybeToList (Map.lookup k (navViews nav)),
          (Tok.Spanned _ Tok.TDashDash : _, Tok.Spanned tsp _, _) <- viewTokens v,
          tsp == sp
        ]

symbolName :: Nav -> Symbol -> Text
symbolName nav sym = case sym of
  Top _ n -> n
  Namespace _ n -> n
  Command _ w -> w
  Module _ -> ""
  Local k sp -> maybe "" id (Map.lookup k (navViews nav) >>= Map.lookup sp . viewSites)

-- | Whether a module is one of the project's dependencies, kept under
-- its dependency cache.
inDependency :: Nav -> FilePath -> Bool
inDependency nav p = cacheParts `isPrefixOf` splitDirectories (normalise (absolute p))
  where
    prog = navProgram nav
    cacheParts = splitDirectories (normalise (absolute (progCacheDir prog)))
    absolute q = if isRelative q then progBaseDir prog </> q else q

-- | The edits that rename what is at a position: every word that
-- stands for it under its own name, in each module that writes one.
-- Refused when the new name is not a name of the same kind, or when it
-- would collide with a name already there (E-NAME-DUPLICATE) or be
-- taken by a local binding of that name.
renameAt :: EditorCache -> FilePath -> Text -> Int -> Int -> Text -> IO (Either Text [(FilePath, Text, [S.Span])])
renameAt cache path src line col new = do
  mnav <- loadNav cache path src
  pure $ do
    nav <- maybe (Left "The document does not load.") Right mnav
    o <- maybe (Left "There is no name here.") Right (occurrenceAt nav line col)
    old <- renamable nav o
    let sym = occSymbol o
    sameKind old new
    let occs = [x | x <- occurrencesOf nav sym, occText x == old]
        sites = nub (occs <> declOccurrences nav sym old)
    noCollision nav sym new sites
    pure
      [ (lmPath lm, lmSource lm, nub [occSpan x | x <- sites, viewKey (occModule x) == viewKey v])
      | v <- nub' [occModule x | x <- sites],
        let lm = viewModule v
      ]
  where
    nub' = Map.elems . Map.fromList . map (\v -> (viewKey v, v))

-- | The declaration of a symbol as an occurrence, wherever it is.
declOccurrences :: Nav -> Symbol -> Text -> [Occurrence]
declOccurrences nav sym old =
  [ Occurrence v (targetSpan d) old sym
  | d <- declaration nav sym,
    v <- maybeToList (Map.lookup (normalise (targetPath d)) (navViews nav)),
    -- A namespace's declaration is its module, not a word.
    case sym of
      Namespace _ _ -> False
      _ -> True
  ]

instance Eq View where
  a == b = viewKey a == viewKey b

instance Eq Occurrence where
  a == b = (viewKey (occModule a), occSpan a) == (viewKey (occModule b), occSpan b)

-- | A new name must be a name of the kind the old one is: a value's a
-- lower-case identifier, a type's or an access constraint's an
-- upper-case one, and no keyword or reserved identifier.
sameKind :: Text -> Text -> Either Text ()
sameKind old new = case (lexTokens "rename" old, lexTokens "rename" new) of
  (Right [Tok.Spanned _ o], Right [Tok.Spanned _ n])
    | kind o == kind n, isJust (kind n), not (new `Set.member` reservedIdentifiers) -> Right ()
  _ -> Left ("'" <> new <> "' is not a name that can stand for '" <> old <> "'.")
  where
    kind (Tok.TLowerId _) = Just False
    kind (Tok.TUpperId _) = Just True
    kind _ = Nothing

-- | A rename that would make a name mean something else is refused:
-- one the new name already has in a module it is written in, or a
-- local binding of the new name that a renamed word would then be
-- taken for.
noCollision :: Nav -> Symbol -> Text -> [Occurrence] -> Either Text ()
noCollision nav sym new sites = case problems of
  [] -> Right ()
  (p : _) -> Left p
  where
    problems = inScopes <> captured <> capturing

    -- The new name already bound at the top level of a module that
    -- will write it (E-NAME-DUPLICATE).
    inScopes = case sym of
      Local _ _ -> []
      _ ->
        [ "E-NAME-DUPLICATE: '" <> new <> "' is already a name in " <> T.pack (lmPath (viewModule v)) <> "."
        | v <- nub [occModule x | x <- sites],
          gs <- maybeToList (Map.lookup (viewKey v) (navScopes nav)),
          Map.member new (gsValues gs) || Map.member new (gsTypes gs) || Map.member new (gsNamespaces gs)
        ]

    -- A renamed word that a local binding of the new name would take.
    captured =
      [ "'" <> new <> "' is a local binding at " <> where_ x <> ", which would take this name."
      | x <- sites,
        let lm = viewModule (occModule x),
        start <- maybeToList (spanStart (occSpan x)),
        (n, bsp) <- localBindingsAt (lmPath lm) (lmModule lm) start,
        n == new,
        Local (viewKey (occModule x)) (nameSpan [tk | (_, tk, _) <- viewTokens (occModule x)] bsp n) /= sym
      ]

    -- A word of the new name that a renamed local binding would take
    -- from what it stands for now.
    capturing = case sym of
      Local k _ ->
        [ "'" <> new <> "' at " <> where_ x <> " would then stand for the renamed binding."
        | v <- maybeToList (Map.lookup k (navViews nav)),
          z@(_, Tok.Spanned sp t, _) <- viewTokens v,
          nameText t == Just new,
          x <- maybeToList (resolveToken nav v z),
          start <- maybeToList (spanStart sp),
          let lm = viewModule v,
          any (\(_, bsp) -> Local k (nameSpan [tk | (_, tk, _) <- viewTokens v] bsp (symbolName nav sym)) == sym) (localBindingsAt (lmPath lm) (lmModule lm) start),
          occSymbol x /= sym
        ]
      _ -> []

    where_ x = case occSpan x of
      S.Span (S.Position f l c) _ -> T.pack f <> ":" <> T.pack (show l) <> ":" <> T.pack (show c)
      S.NoSpan -> "?"
