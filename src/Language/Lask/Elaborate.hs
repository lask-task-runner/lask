{-# LANGUAGE OverloadedStrings #-}

-- | Elaboration: bidirectional type checking (spec 4, 7) combined
-- with static desugaring to the core language (7.6).
--
-- Top-level declarations are typed on demand with memoization;
-- recursion is permitted when the recursive declaration carries a
-- return-type annotation (its header type is then computable without
-- its body).
module Language.Lask.Elaborate
  ( CoreProgram (..),
    SchemaUse (..),
    CommandUse (..),
    CoreDecl (..),
    readFieldType,
    dockerRunOptions,
    imageOptionNames,
    Key,
    StaticParams (..),
    HoverInfo (..),
    elaborateProgram,
    elaborateRecovering,
    Elaborated,
    elaborateModules,
    elaborateRecoveringFrom,
    specName,
    declContract,
    isTemplate,
  )
where

import Control.Monad (when)
import Control.Monad.State.Strict (StateT (runStateT), gets, modify)
import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Core.AST
import Language.Lask.Diagnostic
import Language.Lask.Elaborate.Monad
import Language.Lask.Elaborate.Types
import Language.Lask.Elaborate.Infer
import Language.Lask.Elaborate.Command
import Language.Lask.Elaborate.Class
import Language.Lask.Elaborate.Expr
import Language.Lask.Elaborate.Decl
import Language.Lask.ErrorCode
import Language.Lask.Lexer.Token (Op (..), Spanned (..))
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Module.Resolve (GlobalScope (..), entryPublicValues)
import Language.Lask.Span (Position (..), Span (..))
import Language.Lask.Syntax.AST
import Language.Lask.Types

-- Entry point -----------------------------------------------------------------

-- | Elaborate a program whose names all resolved: the core program,
-- or every independent error found in it (spec 14.3).
elaborateProgram :: Program -> Map FilePath GlobalScope -> Either [Diagnostic] CoreProgram
elaborateProgram prog scopes = case elaborateRecovering prog scopes [] of
  ([], core) -> Right core
  (ds, _) -> Left ds

-- | Elaborate every top-level unit that does not depend on one that
-- failed, given the errors name resolution reported. A unit holding
-- one of those is not elaborated (spec 14.3): its names do not all
-- mean something, and checking it would only report what follows from
-- them. Returns the errors found, first in source order within each
-- unit, and the core program of what did elaborate.
elaborateRecovering :: Program -> Map FilePath GlobalScope -> [Diagnostic] -> ([Diagnostic], CoreProgram)
elaborateRecovering = elaborateRecoveringFrom Nothing

-- | The elaboration of some of a program's modules, which the rest of
-- it can resume from ('elaborateRecoveringFrom'): the language server
-- keeps the one of a project's dependencies, which do not change while
-- the project is edited.
data Elaborated = Elaborated (Set FilePath) St

-- | Elaborate the units of the given modules alone. They must import
-- no module outside them, so that everything elaborating them reaches
-- is among them: the result then depends on nothing but their sources
-- and the program's directories ('recipePath'). The diagnostics are
-- those name resolution reported in these modules. 'Nothing' for an
-- internal error.
elaborateModules :: Program -> Map FilePath GlobalScope -> [Diagnostic] -> [FilePath] -> Maybe Elaborated
elaborateModules prog scopes nameErrors paths =
  case runStateT (elabUnits ctx inBase) (initialSt (restrict (unitsHolding prog nameErrors))) of
    Left _ -> Nothing
    Right ((), st) -> Just (Elaborated base st)
  where
    base = Set.fromList paths
    inBase p = p `Set.member` base
    ctx = Ctx prog scopes Set.empty Map.empty (not (null nameErrors)) Map.empty emptyClassEnv Set.empty (fst (classIndex prog)) (snd (classIndex prog)) knot
    -- The units holding an error elsewhere are not these modules' to
    -- record: the result must not depend on the rest of the program.
    restrict (ds, as, ws) =
      (Set.filter (inBase . fst) ds, Set.filter (inBase . fst) as, Set.filter (inBase . fst) ws)

-- | 'elaborateRecovering', resuming from the elaboration of some of the
-- program's modules when one is given: only the other modules' units
-- are elaborated, and what they reach in the given ones is already
-- there.
elaborateRecoveringFrom :: Maybe Elaborated -> Program -> Map FilePath GlobalScope -> [Diagnostic] -> ([Diagnostic], CoreProgram)
elaborateRecoveringFrom resumed prog scopes nameErrors =
  case runStateT (elabUnits ctx (`Set.notMember` done)) start of
    -- Every unit recovers on its own, so only an internal error in
    -- the recovery itself can get here.
    Left (f, fs) -> (reverse (fsErrors fs) <> [d | Failed d <- [f]], emptyCore)
    Right ((), st) ->
      ( reverse (fsErrors (stFailures st)),
        CoreProgram
          { cpEntry = progEntry prog,
            cpBaseDir = progBaseDir prog,
            cpDecls = stDecls st,
            cpRoots = rootsOf (stDecls st),
            cpInternal = internal,
            cpCommands = Map.map (Map.map ceEnv) (stCommands st),
            cpCommandUses = stCommandUses st,
            cpHover = stHover st,
            -- An expression elaborated twice, by a bidirectional
            -- fallback, reports once.
            cpAdvisories = sortOn advSpan (nub (stAdvisories st)),
            cpDispatched = Map.map Set.toList (stDispatched st),
            cpSchemas = Map.map (Map.mapMaybe ceSchema) (stCommands st),
            cpSchemaUses = stSchemaUses st,
            cpInstances = stInstanceHeads st
          }
      )
  where
    ctx = Ctx prog scopes Set.empty Map.empty (not (null nameErrors)) Map.empty emptyClassEnv Set.empty (fst (classIndex prog)) (snd (classIndex prog)) knot
    failedUnits@(failedDecls, failedAliases, failedWords) = unitsHolding prog nameErrors
    (done, start) = case resumed of
      Nothing -> (Set.empty, initialSt failedUnits)
      Just (Elaborated base st) ->
        let fs = stFailures st
         in ( base,
              st
                { stFailures =
                    fs
                      { fsDecls = Set.union failedDecls (fsDecls fs),
                        fsAliases = Set.union failedAliases (fsAliases fs),
                        fsWords = Set.union failedWords (fsWords fs)
                      }
                }
            )
    internal =
      maybe Set.empty (moduleInternal . lmModule) $
        Map.lookup (progEntry prog) (progModules prog)
    emptyCore =
      CoreProgram (progEntry prog) (progBaseDir prog) Map.empty [] internal Map.empty [] [] [] Map.empty Map.empty [] Map.empty
    rootsOf decls =
      nub $
        [k | k@(p, _) <- Map.keys decls, p == progEntry prog]
          <> [k | (_, k) <- entryPublicValues prog scopes, Map.member k decls]

-- | The state no unit has been elaborated in, given the units that
-- hold an error of name resolution.
initialSt :: (Set Key, Set Key, Set (FilePath, Text)) -> St
initialSt (failedDecls, failedAliases, failedWords) =
  St
    { stDecls = Map.empty,
      stAliases = Map.empty,
      stAliasContracts = Map.empty,
      stLocalContracts = Map.empty,
      stActive = Set.empty,
      stHover = [],
      stCommandUses = [],
      stCommands = Map.empty,
      stCommandsBuilding = Set.empty,
      stAdvisories = [],
      stCurrent = [],
      stDispatched = Map.empty,
      stSchemaUses = [],
      stLocalBounds = Map.empty,
      stInfer = Map.empty,
      stInferNext = 0,
      stQuiet = False,
      stFailures = Failures [] failedDecls failedAliases failedWords,
      stInstanceHeads = Map.empty
    }

-- | Elaborate every unit of the modules the predicate selects.
-- Every module's command declarations are checked, whether or not a
-- command string uses them (spec ch. 5), and so is every type alias,
-- whether or not a type refers to it (spec 4.2).
elabUnits :: Ctx -> (FilePath -> Bool) -> TC ()
elabUnits ctx0 selected = do
  env <- buildClassEnv ctx0
  let ctx = ctx0 {ctxEnv = env}
      modules = filter (selected . lmPath) (Map.elems (progModules (ctxProg ctx)))
  modify (\s -> s {stInstanceHeads = instanceHeads ctx})
  elabUnitsWith ctx modules
  mapM_ (unit . checkClassDecl ctx) [(lmPath lm, d) | lm <- modules, d@(Decl _ DClass {}) <- moduleDecls (lmModule lm)]
  mapM_ (unit . checkInstanceDecl ctx) [(lmPath lm, d) | lm <- modules, d@(Decl _ DInstance {}) <- moduleDecls (lmModule lm)]
  mapM_ (unit . checkClassVarsUsed ctx) [(lmPath lm, d) | lm <- modules, d <- moduleDecls (lmModule lm)]
  specializeEntry ctx (filter (selected . lmPath) [lm | lm <- Map.elems (progModules (ctxProg ctx)), lmPath lm == progEntry (ctxProg ctx)])
  specializeAll ctx
  where
    unit act = recoverTC act >>= either recordFailure pure

elabUnitsWith :: Ctx -> [LoadedModule] -> TC ()
elabUnitsWith ctx modules = do
  mapM_ (commandTable ctx . lmPath) modules
  mapM_
    (tryAliasBody ctx)
    [ (lmPath lm, a)
    | lm <- modules,
      Decl _ (DTypeAlias a _ _) <- moduleDecls (lmModule lm)
    ]
  mapM_
    (tryDemandDecl ctx)
    [ (lmPath lm, n)
    | lm <- modules,
      Decl _ f <- moduleDecls (lmModule lm),
      n <- declValueName f
    ]
  where
    declValueName (DValue n _ _ _) = [n]
    declValueName (DFunction n _ _ _ _ _) = [n]
    declValueName _ = []

-- | The top-level units that hold an error of name resolution: the
-- declarations, the type aliases and the command words declared or
-- imported where one is reported. A name an import binds by mistake
-- (a duplicate) takes the module's own declaration of that name with
-- it; a name it binds to nothing is caught where it is used
-- ('missingDecl').
unitsHolding :: Program -> [Diagnostic] -> (Set Key, Set Key, Set (FilePath, Text))
unitsHolding prog ds =
  ( Set.fromList (concat [vs | (vs, _, _) <- hits]),
    Set.fromList (concat [ts | (_, ts, _) <- hits]),
    Set.fromList (concat [ws | (_, _, ws) <- hits])
  )
  where
    spans = [sp | d <- ds, sp@Span {} <- [diagSpan d]]
    holdsError outer = any (outer `contains`) spans
    hits =
      [ unit (lmPath lm) d
      | lm <- Map.elems (progModules prog),
        d <- moduleDecls (lmModule lm),
        holdsError (declSpan d)
      ]
    unit path (Decl _ f) = case f of
      DValue n _ _ _ -> ([(path, n)], [], [])
      DFunction n _ _ _ _ _ -> ([(path, n)], [], [])
      DTypeAlias n _ _ -> ([], [(path, n)], [])
      DCommand ns _ _ -> ([], [], [(path, n) | Spanned _ n <- ns])
      DImportCommands ns _ -> ([], [], [(path, n) | Spanned _ n <- ns])
      DExportCommandsFrom ns _ -> ([], [], [(path, n) | Spanned _ n <- ns])
      DImportNamed specs _ -> imported path specs
      DExportFrom specs _ -> imported path specs
      DImportNamespace alias _ -> ([(path, alias)], [], [])
      DExportNamespace alias _ -> ([(path, alias)], [], [])
      DWithin _ -> ([], [], [])
      DAccess n _ -> ([], [(path, n)], [])
      DClass n _ ms -> ([(path, m) | m <- n : [mn | ClassMethod _ (Spanned _ mn) _ _ _ _ <- ms]], [], [])
      DInstance {} -> ([], [], [])
    imported path specs =
      ([(path, v) | (v, False) <- bad], [(path, v) | (v, True) <- bad], [])
      where
        bad = [(v, isType v) | ImportSpec sp n a <- specs, holdsError sp, let v = maybe n id a]
    isType t = maybe False (\(c, _) -> c >= 'A' && c <= 'Z') (T.uncons t)

-- | Whether a span lies within another one, in the same file.
contains :: Span -> Span -> Bool
contains (Span s e) (Span s' e') =
  fileName s == fileName s' && (line s, column s) <= (line s', column s') && (line e', column e') <= (line e, column e)
contains _ _ = False

-- Top-level declarations -------------------------------------------------------

-- | The elaborated declaration. One that failed fails what needs it,
-- without reporting anything more.
demandDecl :: Ctx -> Key -> TC CoreDecl
demandDecl ctx key = tryDemandDecl ctx key >>= maybe dependencyFailed pure

-- | Elaborate a declaration once, recording its error if it fails.
-- Nothing when it failed, now or before.
tryDemandDecl :: Ctx -> Key -> TC (Maybe CoreDecl)
tryDemandDecl ctx key@(path, name) = do
  done <- gets stDecls
  failed <- gets (fsDecls . stFailures)
  case Map.lookup key done of
    Just cd -> pure (Just cd)
    Nothing
      | key `Set.member` failed -> pure Nothing
      | otherwise -> do
          d <- maybe (missingDecl ctx ("declaration " <> name)) pure (lookupDeclAst ctx key)
          outer <- gets stCurrent
          r <- recoverTC $ do
            modify (\s -> s {stActive = Set.insert key (stActive s), stCurrent = key : outer})
            loud $ case methodDeclAst ctx key of
              Just (True, _) -> elabMethod ctx path d
              _ -> elabDecl ctx path d
          modify (\s -> s {stCurrent = outer})
          case r of
            Right cd -> do
              modify $ \s ->
                s
                  { stActive = Set.delete key (stActive s),
                    stDecls = Map.insert key cd (stDecls s)
                  }
              pure (Just cd)
            Left f -> do
              recordFailure f
              modifyFailures (\fs -> fs {fsDecls = Set.insert key (fsDecls fs)})
              pure Nothing

elabDecl :: Ctx -> FilePath -> Decl -> TC CoreDecl
elabDecl ctx0 path (Decl sp f) = case f of
  -- Parameters written without annotations have the types their uses
  -- give them (spec 4.3): the declaration is checked as if they were
  -- written, and a recursive call sees them so ('ctxDeclOverride').
  DFunction name tps ps rt w body
    | any needsInference ps -> do
        vs <- typeVarsOf ctx0 path tps
        (ps', extra) <- inferParams (withTypeVars vs ctx0) path Map.empty True ps rt body
        let d' = Decl sp (DFunction name (tps <> extra) ps' rt w body)
        elabDecl (ctx0 {ctxDeclOverride = Map.insert (path, name) d' (ctxDeclOverride ctx0)}) path d'
  DValue name sec Nothing rhs@(Expr rsp (ELambda tps ps rt body))
    | any needsInference ps -> do
        vs <- typeVarsOf ctx0 path tps
        (ps', extra) <- inferParams (withTypeVars vs ctx0) path Map.empty True ps rt body
        let d' = Decl sp (DValue name sec Nothing (rhs {exprF = ELambda (tps <> extra) ps' rt body}))
        _ <- pure rsp
        elabDecl (ctx0 {ctxDeclOverride = Map.insert (path, name) d' (ctxDeclOverride ctx0)}) path d'
  DFunction name tps ps rt _ body -> do
    vs <- typeVarsOf ctx0 path tps
    let ctx = withTypeVars vs ctx0
    (lam, ty, params) <- elabLambda ctx path Map.empty sp (Just name) ps rt body
    pure (CoreDecl path name (map fst vs) ty lam (Just params) (boundMap vs))
  DValue name sec ann rhs -> do
    let ctx = ctx0
    case (exprF rhs, ann) of
      (ELambda (_ : _) _ _ _, Just t) ->
        abort . diag ETypeIllformed (stypeSpan t) $
          "a binding of a lambda with type parameters takes no type annotation: the lambda gives its types"
      _ -> pure ()
    annTy <- traverse (typeFromS ctx path) ann
    case exprF rhs of
      -- A directly lambda-valued binding keeps declaration parameter
      -- info (callable with keyword arguments, spec 7.5), and its type
      -- parameters, as a function declaration does (6.1).
      ELambda tps ps rt body -> do
        case ann of
          Just (SType tsp (SRefined {})) ->
            () <$ abort (diag ETypeRefinement tsp "a function value is not refined: refine its parameters and its result")
          _ -> pure ()
        vs <- typeVarsOf ctx path tps
        -- The annotation's result type is the body's expected type.
        let expectedRet = case annTy of
              Just (TyFun _ r) -> Just r
              _ -> Nothing
        (lam, ty, params) <- elabLambdaExpecting (withTypeVars vs ctx) path Map.empty (exprSpan rhs) (Just name) expectedRet ps rt body
        -- A function-typed binding can never be a secret (6.10 allows
        -- only String); report that before the annotation check.
        _ <- applySecrecy sp name sec ty lam
        case annTy of
          Just t | not (conforms ctx ty t) -> mismatch sp t ty
          Just t -> pure (CoreDecl path name [] t lam (Just params) Map.empty)
          Nothing -> pure (CoreDecl path name (map fst vs) ty lam (Just params) (boundMap vs))
      _ -> do
        (core, ty) <- case annTy of
          Just t -> (,) <$> check ctx path Map.empty rhs t <*> pure t
          Nothing -> infer ctx path Map.empty rhs
        when (ty == TyVoid) $
          abort (diag ETypeIllformed sp "a Void value cannot be bound at top level")
        core' <- applySecrecy sp name sec ty core
        -- Checked once it has its value, which a secret has registered
        -- already, so that a failure masks it (spec 4.7, 12.8).
        k <- maybe (pure Nothing) (contractOf ctx path Map.empty) ann
        pure (CoreDecl path name [] ty (checked k ("the value of '" <> name <> "'") core') Nothing Map.empty)
  _ -> abort (diag ENameUndefined sp "internal: not a value declaration")

-- Refinement types (spec 4.7) ----------------------------------------------------

-- | The entry points the modules below this one call back into
-- ('Knot'), tied here, where they are defined.
knot :: Knot
knot =
  Knot
    { knotPredicate = elabPredicate,
      knotInfer = infer,
      knotCheck = check,
      knotString = elabString,
      knotDemandDecl = demandDecl,
      knotTryDemandDecl = tryDemandDecl
    }

-- | A predicate (spec 4.7): within its fragment, of type @Bool@ with
-- @it@ of the type it refines, and reading nothing but @it@, the
-- locals of @scope@ and the built-ins the fragment names.
elabPredicate :: Ctx -> FilePath -> Locals -> Type -> Expr -> TC Core
elabPredicate ctx path scope base e = do
  predicateFragment (Map.keysSet scope) e
  c <- withLocalContracts (const Map.empty) (check ctx path (Map.insert "it" base scope) e TyBool)
  case [x | x <- universeCore c, CIndex {} <- [coreF x]] of
    x : _ -> abort . diag ETypeRefinement (coreSpan x) $ "an index of an array or a map cannot be written in a predicate: a predicate reads a field of a record only"
    [] -> pure ()
  -- A name of the fragment that a declaration of the program takes
  -- (15.1) is no longer the built-in the fragment means.
  case [(coreSpan x, n) | x <- universeCore c, CVar r <- [coreF x], n <- declared r] of
    (sp, n) : _ ->
      abort . diag ETypeRefinement sp $
        "'" <> n <> "' in a predicate is a declaration of the program, not the built-in: a predicate calls only " <> predicateBuiltinList
    [] -> pure c
  where
    declared r = case r of
      TopRef _ n -> [n]
      InstRef _ n _ -> [n]
      _ -> []

-- | The built-ins a predicate may call (spec 4.7).
predicateBuiltins :: [Text]
predicateBuiltins = ["length", "size", "is_empty", "floor", "ceil", "abs", "min", "max", "clamp", "is_integer", "mod", "contains", "starts_with", "ends_with", "contains_array", "regex_test", "regex_full_test"]

predicateBuiltinList :: Text
predicateBuiltinList = "length, size, is_empty, floor, ceil, abs, min, max, clamp, is_integer, mod, contains, starts_with, ends_with, contains_array of a literal array, and regex_test and regex_full_test of a literal pattern"

-- | The fragment a predicate is written in (spec 4.7): literals, @it@,
-- the parameters @names@ holds, fields of records, arithmetic,
-- comparison, logic, the conditional, and calls of a few built-ins
-- whose arguments are in it too. Anything else is @E-TYPE-REFINEMENT@.
predicateFragment :: Set Text -> Expr -> TC ()
predicateFragment names = go
  where
    go (Expr sp f) = case f of
      ENull -> pure ()
      EBool _ -> pure ()
      ENumber _ -> pure ()
      -- An interpolated string of what the fragment computes.
      EString ps -> mapM_ part ps
      EArray es -> mapM_ go es
      EObject fs -> mapM_ (go . snd) fs
      EVar v
        | v == "it" || v `Set.member` names -> pure ()
        | otherwise ->
            abort . diag ETypeRefinement sp $
              "a predicate reads only it and the parameters declared before it, and '" <> v <> "' is neither"
      EBin o a b
        | o `elem` [OpAdd, OpSub, OpMul, OpDiv, OpEq, OpNe, OpLt, OpLe, OpGt, OpGe, OpAnd, OpOr] -> go a >> go b
        -- A pipe into a built-in the fragment calls with one argument
        -- is that call (6.2).
        | OpPipeR <- o, Expr _ (EVar fn) <- b, fn `elem` predicateBuiltins -> go a
        | OpPipeL <- o, Expr _ (EVar fn) <- a, fn `elem` predicateBuiltins -> go b
        | otherwise -> outside sp "this operator"
      ENot a -> go a
      ENeg a -> go a
      ECond c a b -> go c >> go a >> go b
      -- An if of one expression in each branch is a ?: (6.4).
      EIf c (Block _ [Stmt _ (SExpr a)]) (Just (Block _ [Stmt _ (SExpr b)])) -> go c >> go a >> go b
      -- A field of a record, by name or by a string literal; type
      -- checking tells an index of an array or a map, which is not.
      EDot a _ -> go a
      EIndex a k
        | Expr _ (EString ps) <- k, all isChunk ps -> go a
        | otherwise -> outside sp "an index that is not a string literal"
      ECall (Expr _ (EVar fn)) args
        | fn `elem` predicateBuiltins,
          Just pos <- mapM positional args ->
            case (fn, pos) of
              ("contains_array", xs : rest) -> literalArray xs >> mapM_ go rest
              ("regex_test", [x, pat]) -> go x >> literalString fn pat
              ("regex_full_test", [x, pat]) -> go x >> literalString fn pat
              _ -> mapM_ go pos
      ECall {} -> outside sp "this call"
      _ -> outside sp "this expression"
    isChunk p = case p of
      TPChunk _ _ -> True
      _ -> False
    part p = case p of
      TPChunk _ _ -> pure ()
      TPInterp x -> go x
      TPRaw x -> go x
    positional (Arg _ a) = case a of
      APos x -> Just x
      AKw _ _ -> Nothing
    literal (Expr _ f) = case f of
      ENull -> True
      EBool _ -> True
      ENumber _ -> True
      ENeg x -> literal x
      EString ps -> all isChunk ps
      _ -> False
    literalArray (Expr sp f) = case f of
      EArray es | all literal es -> pure ()
      _ -> outside sp "an array of contains_array that is not a literal"
    literalString fn (Expr sp f) = case f of
      EString ps | all isChunk ps -> pure ()
      _ -> outside sp ("a pattern of " <> fn <> " that is not a literal")
    outside :: Span -> Text -> TC ()
    outside sp what =
      abort . withNote ("a predicate is written with literals, arrays and records of what it is written with, interpolated strings of it, it, the parameters declared before it, fields of records, + - * /, comparisons, && || !, ? : and an if of one expression a branch, |> into a built-in it calls, and calls of " <> predicateBuiltinList) . diag ETypeRefinement sp $
        what <> " cannot be written in a predicate"
