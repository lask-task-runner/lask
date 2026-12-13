-- | Cursor-directed queries over the surface AST for editor tooling:
-- which local bindings are visible at a position, and which call the
-- position sits inside.
module Language.Lask.Syntax.Scope
  ( localsAt,
    localBindingsAt,
    localBindingSites,
    enclosingCall,
    enclosingCallArgs,
    childExprs,
    paramDefaults,
  )
where

import Data.List (nub)
import Data.Maybe (listToMaybe, maybeToList)
import Data.Text (Text)
import Language.Lask.Lexer.Token (Spanned (..))
import Language.Lask.Span (Position (..), Span (..))
import Language.Lask.Syntax.AST
import System.FilePath (normalise)

-- | Local bindings visible at a position, innermost first: function
-- and lambda parameters, @do@ bindings preceding the position, and
-- @for@\/@catch@ variables.
localsAt :: FilePath -> Module -> Position -> [Text]
localsAt path m pos = nub (map fst (localBindingsAt path m pos))

-- | 'localsAt', each name with the span of what binds it: the
-- parameter, the @do@ statement, or the @for@\/@catch@ variable. A
-- name bound twice is listed at each binding, the innermost first.
localBindingsAt :: FilePath -> Module -> Position -> [(Text, Span)]
localBindingsAt path (Module ds _ _) pos = concat (reverse (concatMap goDecl ds))
  where
    at :: Span -> Bool
    at = spanContains path pos

    goDecl (Decl sp f)
      | not (at sp) = []
      | otherwise = case f of
          DValue _ _ _ e -> goExpr e
          DFunction _ _ ps _ _ body ->
            [params ps] <> concatMap goExpr (paramDefaults ps) <> goExpr body
          -- The methods of an instance, and the defaults of a class.
          DInstance _ _ _ _ ms -> concatMap goDecl ms
          DClass _ _ ms ->
            concat
              [ [params (cmParams cm)] <> concatMap goExpr (paramDefaults (cmParams cm)) <> goExpr d
              | cm <- ms,
                at (cmSpan cm),
                d <- maybeToList (cmDefault cm)
              ]
          _ -> []

    params ps = [(paramName p, paramSpan p) | p <- ps]

    goExpr e@(Expr sp f)
      | not (at sp) = []
      | otherwise = case f of
          ELambda _ ps _ b ->
            [params ps] <> concatMap goExpr (paramDefaults ps) <> goExpr b
          EFor (Spanned xsp x) xs b
            | at (blockSpan b) -> [(x, xsp)] : goBlock b
            | otherwise -> goExpr xs
          ETry b mCatch mFin ->
            goBlock b
              <> concat
                [ if at (blockSpan h) then [(c, csp)] : goBlock h else []
                | (Spanned csp c, h) <- maybeToList mCatch
                ]
              <> maybe [] goBlock mFin
          EDo b -> goBlock b
          EIf c t mElse -> goExpr c <> goBlock t <> maybe [] goBlock mElse
          _ -> concatMap goExpr (childExprs e)

    -- A @do@ binding is visible only to the statements after it.
    goBlock (Block sp ss)
      | not (at sp) = []
      | otherwise = go [] (map stmtBinding ss)
      where
        go acc [] = [acc]
        go acc (Stmt ssp sf : rest)
          | at ssp = acc : goStmt sf
          | otherwise = go (acc <> bound ssp sf) rest
        bound ssp (SBind n _ _ _) = [(n, ssp)]
        bound _ _ = []

    goStmt sf = case sf of
      SBind _ _ _ e -> goExpr e
      SFunDecl {} -> goStmt (stmtF (stmtBinding (Stmt NoSpan sf)))
      SExpr e -> goExpr e

-- | Every local binding of a module, with the span of what binds it,
-- as 'localBindingsAt' gives them.
localBindingSites :: Module -> [(Text, Span)]
localBindingSites (Module ds _ _) = concatMap goDecl ds
  where
    goDecl (Decl _ f) = case f of
      DValue _ _ _ e -> goExpr e
      DFunction _ _ ps _ _ body -> params ps <> concatMap goExpr (paramDefaults ps <> [body])
      DInstance _ _ _ _ ms -> concatMap goDecl ms
      DClass _ _ ms ->
        concat
          [ params (cmParams cm) <> concatMap goExpr (paramDefaults (cmParams cm) <> [d])
          | cm <- ms,
            d <- maybeToList (cmDefault cm)
          ]
      _ -> []

    params ps = [(paramName p, paramSpan p) | p <- ps]

    goExpr e@(Expr _ f) =
      ( case f of
          ELambda _ ps _ _ -> params ps
          EFor (Spanned xsp x) _ _ -> [(x, xsp)]
          ETry _ mCatch _ -> [(c, csp) | (Spanned csp c, _) <- maybeToList mCatch]
          _ -> []
      )
        <> concat [stmts b | b <- blocks f]
        <> concatMap goExpr (childExprs e)

    blocks f = case f of
      EDo b -> [b]
      EIf _ t mElse -> t : maybeToList mElse
      EFor _ _ b -> [b]
      ETry b mCatch mFin -> b : map snd (maybeToList mCatch) <> maybeToList mFin
      _ -> []

    stmts (Block _ ss) = [(n, ssp) | Stmt ssp (SBind n _ _ _) <- map stmtBinding ss]

-- | The dotted name of the callee of the innermost call whose
-- argument list the position sits in, e.g. @["tf", "init"]@.
enclosingCall :: FilePath -> Module -> Position -> Maybe [Text]
enclosingCall path m pos = fst <$> enclosingCallArgs path m pos

-- | 'enclosingCall', with the keyword arguments the call already
-- binds, other than one the position is in.
enclosingCallArgs :: FilePath -> Module -> Position -> Maybe ([Text], [Text])
enclosingCallArgs path m pos =
  listToMaybe
    [ (ns, [n | Arg sp (AKw n _) <- args, not (spanContains path pos sp)])
    | Expr _ (ECall fn args) <- reverse (enclosingExprs path m pos),
      afterCallee (exprSpan fn),
      ns <- maybeToList (calleePath fn)
    ]
  where
    afterCallee (Span _ (Position _ l c)) = (line pos, column pos) >= (l, c)
    afterCallee NoSpan = False

    calleePath (Expr _ (EVar n)) = Just [n]
    calleePath (Expr _ (EDot inner (Spanned _ fld))) = (<> [fld]) <$> calleePath inner
    calleePath _ = Nothing

-- | Expressions containing the position, outermost first.
enclosingExprs :: FilePath -> Module -> Position -> [Expr]
enclosingExprs path (Module ds _ _) pos = concatMap goDecl ds
  where
    at = spanContains path pos

    goDecl (Decl sp f)
      | not (at sp) = []
      | otherwise = case f of
          DValue _ _ _ e -> descend e
          DFunction _ _ ps _ _ body -> concatMap descend (paramDefaults ps <> [body])
          _ -> []

    descend e@(Expr sp _)
      | at sp = e : concatMap descend (childExprs e)
      | otherwise = []

childExprs :: Expr -> [Expr]
childExprs (Expr _ f) = case f of
  EString ps -> partExprs ps
  EArray es -> es
  EObject kvs -> map snd kvs
  ELambda _ ps _ b -> paramDefaults ps <> [b]
  ECall fn as -> fn : map argExpr as
  EDot e _ -> [e]
  EIndex e i -> [e, i]
  EBin _ a b -> [a, b]
  ENot e -> [e]
  ENeg e -> [e]
  EDo b -> blockExprs b
  EIf c t mElse -> c : blockExprs t <> maybe [] blockExprs mElse
  ECond c a b -> [c, a, b]
  EFor _ xs b -> xs : blockExprs b
  ECase scrut arms -> maybeToList scrut <> concatMap armExprs arms
  ETry b mCatch mFin ->
    blockExprs b
      <> maybe [] (blockExprs . snd) mCatch
      <> maybe [] blockExprs mFin
  EAsync e -> [e]
  EAwait e -> [e]
  ECommand _ env ps -> maybeToList env <> partExprs ps
  EEnv _ as os -> map argExpr (maybe [] id as <> maybe [] id os)
  _ -> []

armExprs :: CaseArm -> [Expr]
armExprs (CaseArm _ hs b) = headExprs hs <> [b]
  where
    -- Type heads hold no expressions; only value heads do.
    headExprs (Just (ValueHeads es)) = es
    headExprs _ = []

blockExprs :: Block -> [Expr]
blockExprs (Block _ ss) = concatMap (stmtExprs . stmtBinding) ss
  where
    stmtExprs (Stmt _ sf) = case sf of
      SBind _ _ _ e -> [e]
      SFunDecl {} -> stmtExprs (stmtBinding (Stmt NoSpan sf))
      SExpr e -> [e]

partExprs :: [TextPart] -> [Expr]
partExprs ps = [e | TPInterp e <- ps] <> [e | TPRaw e <- ps]

argExpr :: Arg -> Expr
argExpr (Arg _ (APos e)) = e
argExpr (Arg _ (AKw _ e)) = e

paramName :: Param -> Text
paramName (Param _ f) = case f of
  PPositional n _ _ -> n
  PVariadic n _ -> n
  PKeyword n _ _ _ -> n

paramDefaults :: [Param] -> [Expr]
paramDefaults ps = [d | Param _ (PKeyword _ _ _ (Just d)) <- ps]

-- | Whether a span covers a position. The end is exclusive (spans end
-- just past their last character), matching hover; an inclusive end
-- would make two adjacent nodes both match at their boundary.
spanContains :: FilePath -> Position -> Span -> Bool
spanContains path pos (Span (Position f l1 c1) (Position _ l2 c2)) =
  normalise f == normalise path
    && (l1, c1) <= (line pos, column pos)
    && (line pos, column pos) < (l2, c2)
spanContains _ _ NoSpan = False
