{-# LANGUAGE OverloadedStrings #-}

-- | Go to definition: where the name under the cursor is declared,
-- in this module or in any module the program loads, a dependency's
-- included.
--
-- A name is resolved as the checker resolves it (spec 7.2): a
-- reference elaboration recorded takes the declaration it recorded,
-- which keeps a local binding from being taken for a top-level one of
-- the same name; anything else is looked up in the scope of the
-- module, a qualified name (@tools.node.env@, @access.Hermetic@)
-- through the namespaces it is written with, one module after the
-- next. A namespace and the path of an import lead to the module
-- itself.
module Language.LSP.Lask.Definition
  ( Target (..),
    definitionAt,
  )
where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, maybeToList)
import Data.Text (Text)
import Language.Lask (Partial (..), compileTextPartial)
import Language.Lask.Elaborate (CommandUse (..), CoreProgram (..), HoverInfo (..))
import Language.Lask.Lexer (lexTokens)
import qualified Language.Lask.Lexer.Token as Tok
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Module.Resolve (GlobalScope (..), TypeTarget (..), ValueTarget (..))
import qualified Language.Lask.Syntax.AST as AST
import qualified Language.Lask.Span as S
import System.FilePath (normalise)

-- | A place a name is declared: the file, its text, and the span of
-- the name there (the start of the file for a module).
data Target = Target
  { targetPath :: FilePath,
    targetSource :: Text,
    targetSpan :: S.Span
  }
  deriving (Show, Eq)

-- | The declarations of what is at a 1-based line and column of a
-- document, the column counted in characters.
definitionAt :: FilePath -> Text -> Int -> Int -> IO [Target]
definitionAt path src line col = case lexTokens path src of
  Left _ -> pure []
  Right toks -> do
    p <- compileTextPartial path src
    pure $ case (commandWordAt p, tokenAt (concatMap flatten toks)) of
      (Just w, _) -> commandTarget p w
      (Nothing, Nothing) -> []
      (Nothing, Just (before, Tok.Spanned sp t, after)) -> case t of
        Tok.TString _ -> importTarget p sp
        Tok.TRawString _ -> importTarget p sp
        Tok.TLowerId n -> nameTarget p sp (qualifiers before) n (followedByDot after)
        Tok.TUpperId n -> nameTarget p sp (qualifiers before) n (followedByDot after)
        _ -> []
  where
    pos = (line, col)

    -- A command word: one that gave a command string its environment
    -- (spec 10.9), or one a command declaration or an import of
    -- command words writes.
    commandWordAt p =
      listToMaybe $
        [ w
        | core <- maybeToList (partialCore p),
          cu <- cpCommandUses core,
          Tok.Spanned sp w <- cuWords cu,
          inFile sp,
          covers sp || endsAt sp
        ]
          <> [ w
             | prog <- maybeToList (partialProgram p),
               lm <- maybeToList (moduleIn prog path),
               AST.Decl _ f <- AST.moduleDecls (lmModule lm),
               Tok.Spanned sp w <- commandWords f,
               covers sp
             ]

    -- The command declaration that registers a word, followed from
    -- this module through the imports of command words that bring it.
    commandTarget p w = case partialProgram p of
      Nothing -> []
      Just prog -> go prog [] (maybe path lmPath (moduleIn prog path))
      where
        go prog seen key
          | key `elem` seen = []
          | otherwise = case moduleIn prog key of
              Nothing -> []
              Just lm ->
                take 1 $
                  [ Target (lmPath lm) (lmSource lm) sp
                  | AST.Decl _ (AST.DCommand ns _ _) <- AST.moduleDecls (lmModule lm),
                    Tok.Spanned sp w' <- ns,
                    w' == w
                  ]
                    <> [ t
                       | AST.Decl _ f <- AST.moduleDecls (lmModule lm),
                         (ns, i) <- importedCommands f,
                         w `elem` map Tok.spannedValue ns,
                         next <- maybeToList (Map.lookup i (lmImportKeys lm)),
                         t <- go prog (key : seen) next
                       ]
    commandWords f = case f of
      AST.DCommand ns _ _ -> ns
      _ -> concatMap fst (importedCommands f)
    importedCommands f = case f of
      AST.DImportCommands ns i -> [(ns, i)]
      AST.DExportCommandsFrom ns i -> [(ns, i)]
      _ -> []

    -- The token under the cursor, or the name that ends right at it:
    -- the cursor is often just past the name it is on, before the
    -- parenthesis or the dot that follows.
    tokenAt toks =
      listToMaybe $
        [z | z@(_, Tok.Spanned sp t, _) <- zips, covers sp, isName t]
          <> [z | z@(_, Tok.Spanned sp t, _) <- zips, isName t, endsAt sp]
          <> [z | z@(_, Tok.Spanned sp _, _) <- zips, covers sp]
      where
        zips = [(reverse (take i toks), tk, drop (i + 1) toks) | (i, tk) <- zip [0 ..] toks]
    covers (S.Span (S.Position _ l1 c1) (S.Position _ l2 c2)) = (l1, c1) <= pos && pos < (l2, c2)
    covers S.NoSpan = False
    endsAt (S.Span _ (S.Position _ l2 c2)) = (l2, c2) == pos
    endsAt S.NoSpan = False
    isName (Tok.TLowerId _) = True
    isName (Tok.TUpperId _) = True
    isName _ = False

    -- The namespaces a name is qualified with, outermost first: @a.b.@
    -- before it, written with nothing between.
    qualifiers (Tok.Spanned dsp Tok.TDot : Tok.Spanned qsp (Tok.TLowerId q) : rest)
      | adjacent qsp dsp = qualifiers rest <> [q]
    qualifiers _ = []
    adjacent (S.Span _ e) (S.Span s _) = e == s
    adjacent _ _ = False

    followedByDot (Tok.Spanned _ Tok.TDot : _) = True
    followedByDot _ = False

    -- The path of an import or a re-export leads to the module it
    -- names.
    importTarget p sp =
      [ moduleTarget prog key
      | prog <- maybeToList (partialProgram p),
        lm <- maybeToList (moduleIn prog path),
        AST.Decl dsp f <- AST.moduleDecls (lmModule lm),
        within sp dsp,
        imported <- importPath f,
        key <- maybeToList (Map.lookup imported (lmImportKeys lm))
      ]
    importPath f = case f of
      AST.DImportNamed _ i -> [i]
      AST.DImportNamespace _ i -> [i]
      AST.DExportFrom _ i -> [i]
      AST.DExportNamespace _ i -> [i]
      AST.DImportCommands _ i -> [i]
      AST.DExportCommandsFrom _ i -> [i]
      _ -> []
    within (S.Span a b) (S.Span s e) = s <= a && b <= e
    within _ _ = False

    nameTarget p sp quals n dotted = case partialProgram p of
      Nothing -> []
      Just prog
        -- A namespace before a dot is not the reference recorded
        -- over the qualified name.
        | null quals,
          not dotted,
          Just hi <- recorded p sp ->
            -- A local binding or a builtin has no declaration to go to.
            [t | key <- maybeToList (hiDecl hi), t <- declTarget prog key]
        | otherwise ->
            let here = maybe path lmPath (moduleIn prog path)
             in case foldl (>>=) (Just here) (map (namespaceIn p) quals) of
                  Nothing -> []
                  Just key -> inScope p prog key n dotted

    -- What a name is in a module's scope. A name before a dot is a
    -- namespace when it can be one.
    inScope p prog key n dotted = case Map.lookup key (partialScopes p) of
      Nothing -> []
      Just gs
        | dotted, Just m <- Map.lookup n (gsNamespaces gs) -> [moduleTarget prog m]
        | Just (VTopLevel k d) <- Map.lookup n (gsValues gs) -> declTarget prog (k, d)
        | Just (TAlias k d) <- Map.lookup n (gsTypes gs) -> declTarget prog (k, d)
        | Just m <- Map.lookup n (gsNamespaces gs) -> [moduleTarget prog m]
        | otherwise -> []

    namespaceIn p q key = Map.lookup key (partialScopes p) >>= Map.lookup q . gsNamespaces

    -- The innermost reference elaboration recorded at the name.
    recorded p sp = do
      core <- partialCore p
      listToMaybe
        (sortOn (size . hiSpan) [hi | hi <- cpHover core, inFile (hiSpan hi), overlaps (hiSpan hi) sp])
    inFile (S.Span (S.Position f _ _) _) = normalise f == normalise path
    inFile S.NoSpan = False
    overlaps (S.Span a b) (S.Span s e) = a < e && s < b
    overlaps _ _ = False
    size (S.Span (S.Position _ l1 c1) (S.Position _ l2 c2)) = (l2 - l1, c2 - c1)
    size S.NoSpan = (maxBound, maxBound)

-- | A token followed by the tokens written inside it: the environment
-- of a command (@$[tools.node.env()]@) and the holes of a string or a
-- command (@#{access.github_api}@).
flatten :: Tok.Spanned Tok.Token -> [Tok.Spanned Tok.Token]
flatten tk@(Tok.Spanned _ t) = tk : case t of
  Tok.TString ps -> parts ps
  Tok.TCommand _ env ps -> maybe [] (concatMap flatten) env <> parts ps
  Tok.TBracedCommand _ env ps -> maybe [] (concatMap flatten) env <> parts ps
  _ -> []
  where
    parts = concatMap part
    part (Tok.Interp ts) = concatMap flatten ts
    part (Tok.RawInterp ts) = concatMap flatten ts
    part (Tok.Chunk _ _) = []

-- | The module a path names, its key spelt as the loader spelt it.
moduleIn :: Program -> FilePath -> Maybe LoadedModule
moduleIn prog p =
  listToMaybe [lm | (k, lm) <- Map.toList (progModules prog), normalise k == normalise p]

moduleTarget :: Program -> FilePath -> Target
moduleTarget prog key =
  let (file, text) = maybe (key, "") (\lm -> (lmPath lm, lmSource lm)) (moduleIn prog key)
      start = S.Position file 1 1
   in Target file text (S.Span start start)

-- | The name of a declaration in the module that declares it: a value,
-- a function, a type alias, an access constraint, a class or a method
-- of one.
declTarget :: Program -> (FilePath, Text) -> [Target]
declTarget prog (key, name) = case moduleIn prog key of
  Nothing -> []
  Just lm ->
    take 1 $
      [ Target (lmPath lm) (lmSource lm) (nameIn lm sp)
      | AST.Decl sp f <- AST.moduleDecls (lmModule lm),
        declares f
      ]
        <> [ Target (lmPath lm) (lmSource lm) msp
           | AST.Decl _ (AST.DClass _ _ ms) <- AST.moduleDecls (lmModule lm),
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

    -- The name where the declaration writes it: its first occurrence
    -- in the declaration, past any marker and keyword before it.
    nameIn lm sp = case lexTokens (lmPath lm) (lmSource lm) of
      Right ts
        | (nsp : _) <- [tsp | Tok.Spanned tsp t <- ts, named t, inside tsp sp] -> nsp
      _ -> sp
    named (Tok.TLowerId n) = n == name
    named (Tok.TUpperId n) = n == name
    named _ = False
    inside (S.Span a b) (S.Span s e) = s <= a && b <= e
    inside _ _ = False
