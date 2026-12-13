{-# LANGUAGE OverloadedStrings #-}

-- | Classes and instances (spec 4.6): checking their declarations,
-- building the class environment, and specializing what is generic
-- over a class at the types it is used at.
module Language.Lask.Elaborate.Class
  ( notAClass,
    methodDeclAst,
    elabMethod,
    isTemplate,
    dictBound,
    orderNative,
    orderOpName,
    builtinRef,
    specName,
    instantiateRef,
    implKey,
    buildClassEnv,
    orderableInfo,
    instanceClass,
    checkClassDecl,
    checkClassVarsUsed,
    checkInstanceDecl,
    instanceMethodDecls,
    specializeAll,
    specializeEntry,
    rewriteDecl,
    resolveInst,
    ensureSpec,
    universeCore,
    resolveBuiltinOp,
    instanceMethod,
    instanceHeads,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Control.Monad.State.Strict (gets, modify)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Core.AST
import Language.Lask.Diagnostic
import Language.Lask.Elaborate.Knot
import Language.Lask.Elaborate.Monad
import Language.Lask.Elaborate.ClassEnv
import Language.Lask.Elaborate.Types
import Language.Lask.Elaborate.Infer
import Language.Lask.ErrorCode
import Language.Lask.Lexer.Token (Spanned (..))
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Span (Position (..), Span (..))
import Language.Lask.Syntax.AST
import Language.Lask.Deps.Cache (inCache)
import Language.Lask.Types

-- Classes and instances (spec 4.6) --------------------------------------------

-- | A class is written where a bound is (spec 4.6): it is no value.
notAClass :: Ctx -> Span -> Text -> Key -> TC ()
notAClass ctx sp n key = case classDeclAst ctx key of
  Just _ -> abort (diag ETypeMismatch sp ("'" <> n <> "' is a class, which is written as a bound (<T: " <> n <> ">), not as a value"))
  Nothing -> pure ()

-- | The declaration a method's key names (spec 4.6): the method itself,
-- whose signature is all there is to it (True), or, under its name with
-- @#default@, its default body (False).
methodDeclAst :: Ctx -> Key -> Maybe (Bool, Decl)
methodDeclAst ctx (path, name) = do
  let (m, isDefault) = maybe (name, False) (\b -> (b, True)) (T.stripSuffix "#default" name)
  cn <- Map.lookup (path, m) (ctxMethodClass ctx)
  (_, TypeParam tv _, ms) <- Map.lookup (path, cn) (ctxClassDecls ctx)
  ClassMethod sp _ ps rt d _ <- listToMaybe [cm | cm@(ClassMethod _ (Spanned _ mn) _ _ _ _) <- ms, mn == m]
  body <- if isDefault then d else Just (fromMaybe (Expr sp ENull) d)
  pure (not isDefault, Decl sp (DFunction m [TypeParam tv (Just (SBoundClass path cn))] ps (Just rt) Nothing body))

-- | A method: its signature alone (spec 4.6). Its core is never run:
-- every reference to it is to the method of an instance.
elabMethod :: Ctx -> FilePath -> Decl -> TC CoreDecl
elabMethod ctx path (Decl sp f) = case f of
  DFunction m tps ps (Just rt) _ _ -> do
    vs <- typeVarsOf ctx path tps
    let ctx' = withTypeVars vs ctx
    params <- headerStaticParams ctx' path ps
    ret <- typeFromS ctx' path rt
    pure (CoreDecl path m (map fst vs) (TyFun (map snd (spPositional params)) ret) (Core sp CNull) (Just params) (boundMap vs))
  _ -> abort (diag ENameUndefined sp "internal: not a method")

-- | A declaration with a type parameter bounded by a class: generic,
-- and run only as specialized (spec 4.6).
--
-- One bounded by @orderable@ alone is generic only where its body
-- orders a value of its type parameter's type, which a value of an
-- instance type is ordered by its instance to do.
isTemplate :: CoreDecl -> Bool
isTemplate cd =
  any (any isClass . boundParts) (Map.elems (cdBounds cd))
    -- A declaration without type parameters orders nothing of its own.
    || not (null (cdTypeVars cd))
      && or
      [ v `elem` cdTypeVars cd
      | CVar (InstRef _ _ inst) <- map coreF (universeCore (cdCore cd)),
        (_, t) <- inst,
        v <- typeVars t
      ]
  where
    isClass b = case b of
      BoundClass _ -> True
      _ -> False

-- | A bound an instantiation has to be followed through: one with a
-- class, or @orderable@, which an instance may give a type (spec 4.6).
dictBound :: Bound -> Bool
dictBound = any one . boundParts
  where
    one b = case b of
      BoundClass _ -> True
      BoundNamed BOrderable -> True
      _ -> False

-- | Whether values of a type are ordered by the language (spec 15.4)
-- rather than by an instance: Number and String, a type still to be
-- found while parameters are inferred (that check is not the one that
-- runs), a type parameter of a local function, which is never
-- specialized, and a type parameter bounded by @keyable@, which stands
-- for Number or String (spec 4.4).
orderNative :: Ctx -> Type -> Bool
orderNative ctx t = case t of
  TyVar v ->
    isInferVar v
      || v `Set.member` ctxLocalVars ctx
      || T.isInfixOf "@" v
      || maybe False (`boundEntails` BKeyable) (boundOf ctx v)
  _ -> nativeOrderable t || hasInfer t

-- | The name a built-in order operation is specialized under.
orderOpName :: PrimOp -> Text
orderOpName p = case p of
  PLt -> "<"
  PLe -> "<="
  PGt -> ">"
  _ -> ">="

-- | A built-in at the types a call or reference instantiates it at:
-- itself, unless an @orderable@ type parameter of it is at a type the
-- language does not order, where it is the built-in specialized to the
-- instance's order (spec 4.6).
builtinRef :: Ctx -> Span -> Text -> Map Text Bound -> Subst -> TC Core
builtinRef ctx sp name bounds subst = do
  vs <- gets stInfer
  let inst = [(v, zonkWith vs t) | (v, BoundNamed BOrderable) <- Map.toList bounds, Just t <- [Map.lookup v subst]]
  pure $
    if all (orderNative ctx . snd) inst
      then Core sp (CVar (BuiltinRef name))
      else Core sp (CVar (InstRef builtinClassModule name inst))

-- | The name of a declaration specialized at the types of its type
-- parameters with a class bound, in the order of their names.
specName :: Text -> [(Text, Type)] -> Text
specName n inst = n <> "<" <> T.intercalate ", " (map (renderType . snd) (sortOn fst inst)) <> ">"

-- | A reference to a declaration, at the types its class-bounded type
-- parameters are instantiated at.
instantiateRef :: Core -> [(Text, Type)] -> Core
instantiateRef c [] = c
instantiateRef (Core sp (CVar (TopRef p n))) inst = Core sp (CVar (InstRef p n (sortOn fst inst)))
instantiateRef c _ = c

-- | The key of a method an instance writes.
implKey :: InstanceInfo -> Text -> Key
implKey ii m = (iiModule ii, snd (iiClass ii) <> "<" <> renderType (iiHead ii) <> ">." <> m)

-- | Read the program's classes and instances. Nothing is reported
-- here: what does not read is left out, and reported by the check of
-- the class or instance it is in.
buildClassEnv :: Ctx -> TC ClassEnv
buildClassEnv ctx = do
  q <- gets stQuiet
  modify (\s -> s {stQuiet = True})
  classes <-
    Map.fromList
      <$> sequence
        [ do
            let ref = classRefOf ctx key
                ctx' = withTypeVars [(v, Just (BoundClass ref))] ctx
            methods <-
              sequence
                [ do
                    r <- recoverTC (TyFun <$> paramHeaderTypes ctx' path ps <*> typeFromS ctx' path rt)
                    pure (mn, MethodInfo ps d (either (const Nothing) Just r))
                | ClassMethod _ (Spanned _ mn) ps rt d _ <- ms
                ]
            pure (key, ClassInfo tp methods)
        | lm <- Map.elems (progModules (ctxProg ctx)),
          let path = lmPath lm,
          Decl _ (DClass n tp@(TypeParam (Spanned _ v) _) ms) <- moduleDecls (lmModule lm),
          let key = (path, n)
        ]
  instances <-
    catMaybes
      <$> sequence
        [ case either (const Nothing) Just (instanceClass ctx path qual c) of
            Nothing -> pure Nothing
            Just ck -> do
              r <- recoverTC $ do
                vs <- typeVarsOf ctx path tps
                (,) vs <$> typeFromS (withTypeVars vs ctx) path t
              let methods = maybe [] ciMethods (Map.lookup ck (Map.insert orderableKey orderableInfo classes))
              pure (either (const Nothing) (\(vs, ht) -> Just (InstanceInfo path sp ck ht (instanceMethodDecls methods ds) tps vs)) r)
        | -- Dependencies first (progOrder), so that of two instances
          -- for one type, the later is the one reported.
          path <- progOrder (ctxProg ctx),
          Just lm <- [Map.lookup path (progModules (ctxProg ctx))],
          Decl sp (DInstance tps qual (Spanned _ c) t ds) <- moduleDecls (lmModule lm)
        ]
  modify (\s -> s {stQuiet = q})
  let classes' = Map.insert orderableKey orderableInfo classes
      synthetic =
        Map.fromList
          [ (implKey ii mn, implDecl ci ii d)
          | ii <- instances,
            Just ci <- [Map.lookup (iiClass ii) classes'],
            d@(Decl _ (DFunction mn [] _ _ Nothing _)) <- iiDecls ii
          ]
  pure (ClassEnv classes' instances synthetic)
  where
    -- A method written in an instance, with the types the class gives
    -- it written in where it leaves them out.
    implDecl ci ii d@(Decl dsp df) = case df of
      DFunction mn _ ps rt w body
        | Just mi <- lookup mn (ciMethods ci),
          Just (TyFun pts r) <- miType mi,
          length pts == length ps ->
            let TypeParam (Spanned _ v) _ = ciParam ci
                sub = applySubst (Map.singleton v (iiHead ii))
                fill (Param psp pf) pt = Param psp $ case pf of
                  PPositional n sec Nothing -> PPositional n sec (Just (typeToS psp (sub pt)))
                  other -> other
             in Decl dsp (DFunction mn (iiTypeParams ii) (zipWith fill ps pts) (rt <|> Just (typeToS dsp (sub r))) w body)
      _ -> d

-- | The built-in class @orderable@ (spec 4.6): its method @compare@,
-- whose built-in instances are Number and String.
orderableInfo :: ClassInfo
orderableInfo =
  ClassInfo
    (TypeParam (Spanned NoSpan "T") (Just (SBoundNamed (Spanned NoSpan "comparable"))))
    [ ( "compare",
        MethodInfo
          [Param NoSpan (PPositional n Public (Just (SType NoSpan (SNamed Nothing "T" [])))) | n <- ["a", "b"]]
          Nothing
          (Just (TyFun [TyVar "T", TyVar "T"] TyNumber))
      )
    ]

-- | The class an instance declaration is of: a class in scope, or the
-- built-in @orderable@. The other named bounds are closed classes,
-- whose instances are the types the language gives them.
instanceClass :: Ctx -> FilePath -> Maybe (Spanned Text) -> Text -> Either Text Key
instanceClass ctx path qual c = case (qual, namedBoundFromText c) of
  (Nothing, Just BOrderable) -> Right orderableKey
  (Nothing, Just nb) ->
    Left ("'" <> renderNamedBound nb <> "' is a closed class: its instances are the types the language makes " <> renderNamedBound nb <> ", and no others are declared")
  _ -> maybe (Left ("'" <> maybe "" ((<> ".") . spannedValue) qual <> c <> "' is not a class")) Right (classNamed ctx path (spannedValue <$> qual) c)

-- | Check a class declaration (spec 4.6), and the signatures and
-- default bodies of its methods.
checkClassDecl :: Ctx -> (FilePath, Decl) -> TC ()
checkClassDecl ctx (path, Decl sp f) = case f of
  DClass n tp@(TypeParam _ mb) ms -> do
    when (isJust (namedBoundFromText n)) $
      abort (diag ENameDuplicate sp ("'" <> n <> "' is a named bound, which no class can be called"))
    case mb of
      Just (SBoundType st) ->
        abort (diag ETypeIllformed (stypeSpan st) "a class's type parameter is bounded by a named bound or by another class, not by a type")
      _ -> pure ()
    _ <- typeVarsOf ctx path [tp]
    when ((path, n) `elem` superChain (path, n)) $
      abort (diag ETypeIllformed sp ("class '" <> n <> "' is its own superclass"))
    sequence_
      [ abort (diag ETypeIllformed (stypeSpan t) ("'" <> m <> "', written as a value, has the type of a function, written Function<...>"))
      | ClassMethod _ (Spanned _ m) _ _ _ (Just (t, _)) <- ms,
        case stypeF t of
          SFunction {} -> False
          _ -> True
      ]
    sequence_
      [ abort (diag ETypeIllformed psp "a method takes positional parameters, each with its type written")
      | ClassMethod _ _ ps _ _ _ <- ms,
        Param psp pf <- ps,
        case pf of
          PPositional _ Public (Just _) -> False
          _ -> True
      ]
    -- A signature states types, which each instance's method refines
    -- as a function declaration does (spec 4.6, 4.7).
    sequence_
      [ abort (diag ETypeRefinement (stypeSpan t) "the signature of a method is not refined: refine the parameters of an instance's method")
      | ClassMethod _ _ ps _ _ _ <- ms,
        Param _ (PPositional _ _ (Just t@(SType _ (SRefined {})))) <- ps
      ]
    sequence_
      [ do
          r <- tryDemandDecl ctx (path, m)
          -- A method whose signature does not mention the type parameter
          -- has nothing at a call to say which instance it means.
          case r of
            Just cd
              | tv `notElem` typeVars (cdType cd) ->
                  abort . diag ETypeIllformed msp $
                    "'" <> m <> "' does not mention " <> tv <> " in its parameters or its result, so no call of it can say which instance of " <> n <> " it means"
            _ -> pure ()
          when (isJust d) (() <$ tryDemandDecl ctx (path, m <> "#default"))
      | ClassMethod _ (Spanned msp m) _ _ d _ <- ms
      ]
  _ -> pure ()
  where
    tv = case f of
      DClass _ (TypeParam (Spanned _ v) _) _ -> v
      _ -> ""
    superChain = go (16 :: Int)
      where
        go 0 _ = []
        go k key = case classSuper ctx key of
          Just (Right s) -> s : go (k - 1) s
          _ -> []

-- | A type parameter with a bound an instance has to be found for -- a
-- class, orderable included -- appears in the declaration's type: its
-- parameters or its result (spec 4.6). Otherwise nothing at a call
-- determines it, and no call could say which instance it means.
checkClassVarsUsed :: Ctx -> (FilePath, Decl) -> TC ()
checkClassVarsUsed ctx (path, Decl _ f) = case header of
  Just (name, tps@(_ : _)) -> do
    r <- tryDemandDecl ctx (path, name)
    case r of
      Just cd ->
        sequence_
          [ abort . diag ETypeIllformed vsp $
              "type parameter '" <> v <> "' is bounded by " <> renderBound b <> ", and appears in no parameter or result type of '" <> name <> "', so no call can say which instance it means"
          | TypeParam (Spanned vsp v) (Just _) <- tps,
            Just b <- [Map.lookup v (cdBounds cd)],
            dictBound b,
            v `notElem` used cd
          ]
      Nothing -> pure ()
  _ -> pure ()
  where
    header = case f of
      DFunction n tps _ _ _ _ -> Just (n, tps)
      DValue n _ _ (Expr _ (ELambda tps _ _ _)) -> Just (n, tps)
      _ -> Nothing
    used cd = typeVars (cdType cd) <> maybe [] (concatMap (typeVars . snd) . spKeywords) (cdParams cd)

-- | Check an instance declaration (spec 4.6): its class and type, where
-- it may be declared, that it is the only one, its superclass, and its
-- methods against the class's signatures.
checkInstanceDecl :: Ctx -> (FilePath, Decl) -> TC ()
checkInstanceDecl ctx (path, Decl sp f) = case f of
  DInstance tps qual (Spanned csp c) st ds0 -> do
    let written = maybe "" ((<> ".") . spannedValue) qual <> c
        display = written <> "<" <> renderSType st <> ">"
    ck <- case instanceClass ctx path qual c of
      Right k -> pure k
      Left msg
        | isJust (namedBoundFromText c) && isNothing qual -> abort (diag ETypeInstance csp msg)
        | otherwise -> abort (diag ENameUndefined csp msg)
    ci <- maybe dependencyFailed pure (Map.lookup ck (clsClasses (ctxEnv ctx)))
    vs <- typeVarsOf ctx path tps
    let ictx = withTypeVars vs ctx
    ht <- typeFromS ictx path st
    when (ht == TyAny || ht == TyVoid || not (wellFormed ht)) $
      abort (diag ETypeIllformed (stypeSpan st) ("there is no instance for " <> renderType ht <> ": an instance is for a type other than Any and Void"))
    -- A parametric instance is for the types its type has, each of its
    -- type parameters standing for a part of them (spec 4.6).
    case ht of
      TyVar _ -> abort (diag ETypeIllformed (stypeSpan st) "an instance is for a type that is more than a type parameter")
      _ -> pure ()
    case [v | (v, _) <- vs, v `notElem` typeVars ht] of
      v : _ -> abort (diag ETypeIllformed (stypeSpan st) ("the type parameter '" <> v <> "' of the instance is not in its type, so nothing says what it is"))
      [] -> pure ()
    when (varInUnion ht) $
      abort (diag ETypeIllformed (stypeSpan st) "a type parameter of an instance is not a member of a union: its type matches a type part by part")
    -- Instances are of the class's module, or of the project: a
    -- dependency cannot declare one for another's class (spec 4.6).
    let prog = ctxProg ctx
    unless (path == fst ck || isNothing (inCache (progCacheDir prog) path)) $
      abort (diag ETypeInstance sp ("an instance of '" <> written <> "' is declared in the module of the class or in the project, not in a dependency"))
    when (ck == orderableKey && nativeOrderable ht) $
      abort (diag ENameDuplicate sp (renderType ht <> " is orderable by the language, which is its one instance of orderable"))
    -- Instances whose types have one in common, after this one in the
    -- order of the modules, are reported where they are.
    let others = [ii | ii <- clsInstances (ctxEnv ctx), iiClass ii == ck, headsOverlap (map fst (iiParams ii)) (iiHead ii) (map fst vs) ht]
    case others of
      earlier : _
        | (iiModule earlier, iiSpan earlier) /= (path, sp) ->
            abort . withNote ("the other is at " <> renderAt (iiSpan earlier)) $
              diag ENameDuplicate sp ("duplicate instance " <> display <> ": a type has one instance of a class, and this one is for a type that another is for")
      _ -> pure ()
    case classSuper ctx ck of
      Just (Left nb)
        | not (holdsAt ictx path nb ht) ->
            abort (diag ETypeInstance sp ("'" <> written <> "' is a class of " <> renderNamedBound nb <> " types, and " <> renderType ht <> " is not " <> renderNamedBound nb))
      Just (Right sk)
        | isNothing (instanceFor ictx (Just path) sk ht) ->
            abort (diag ETypeInstance sp ("an instance " <> display <> " needs an instance " <> snd sk <> "<" <> renderSType st <> "> in effect here"))
      _ -> pure ()
    let methods = ciMethods ci
        ds = instanceMethodDecls methods ds0
        names = [n | Decl _ (DFunction n _ _ _ _ _) <- ds] <> [n | Decl _ (DValue n _ _ _) <- ds]
    sequence_ [methodShape (map fst methods) d | d <- ds]
    case [n | (n : _ : _) <- group' names] of
      n : _ -> abort (diag ENameDuplicate sp ("the instance " <> display <> " defines '" <> n <> "' more than once"))
      [] -> pure ()
    case [m | (m, mi) <- methods, isNothing (miDefault mi), m `notElem` names] of
      [] -> pure ()
      missing ->
        abort (diag ETypeInstance sp ("the instance " <> display <> " does not define " <> T.intercalate ", " ["'" <> m <> "'" | m <- missing] <> ", which " <> written <> " has no default for"))
    let ii = InstanceInfo path sp ck ht ds tps vs
        TypeParam (Spanned _ v) _ = ciParam ci
    sequence_
      [ do
          r <- tryDemandDecl ctx (implKey ii m)
          case (r, miType mi) of
            (Just cd, Just expected)
              | let want = applySubst (Map.singleton v ht) expected,
                cdType cd /= want ->
                  abort . withExpectedActual (renderType want) (renderType (cdType cd)) $
                    diag ETypeMismatch dsp ("'" <> m <> "' of " <> display <> " has to have the type the class gives it")
            _ -> pure ()
      | Decl dsp (DFunction m _ _ _ _ _) <- ds,
        Just mi <- [lookup m methods]
      ]
  _ -> pure ()
  where
    group' xs = [[x | x' <- xs, x' == x] | x <- nub xs]
    varInUnion t = case t of
      TyUnion ms -> any (not . null . typeVars) ms
      TyArray e -> varInUnion e
      TyMap _ e -> varInUnion e
      TyAsync e -> varInUnion e
      TyRecord fs -> any (varInUnion . fieldType) (Map.elems fs)
      TyFun ps r -> any varInUnion (r : ps)
      _ -> False
    renderAt (Span (Position fl l _) _) = T.pack fl <> ":" <> T.pack (show l)
    renderAt NoSpan = "another module"
    methodShape known (Decl dsp df) = case df of
      DValue n sec ann _
        | n `notElem` known ->
            abort . suggesting n known $ diag ENameUndefined dsp ("the class has no method '" <> n <> "'")
        | sec == Secret -> abort (diag ETypeIllformed dsp ("'" <> n <> "' is a method, which is no secret binding"))
        | Just t <- ann ->
            abort (diag ETypeIllformed (stypeSpan t) ("'" <> n <> "', written as a value, has the type of a function, written Function<...>"))
      DFunction n tps ps _ w _
        | n `notElem` known ->
            abort . suggesting n known $ diag ENameUndefined dsp ("the class has no method '" <> n <> "'")
        | not (null tps) -> abort (diag ETypeIllformed dsp "a method of an instance declares no type parameters: the class gives its types")
        | isJust w -> abort (diag ETypeIllformed dsp "a method of an instance takes the access constraint of its module; it writes no within of its own")
        | Just mi <- lookup' n,
          length [() | Param _ (PPositional {}) <- ps] /= length ps || length ps /= length (miParams mi) ->
            abort (diag ETypeArity dsp ("'" <> n <> "' takes the " <> T.pack (show (length (miParams mi))) <> " positional parameters the class gives it"))
        | otherwise -> pure ()
      _ -> pure ()
      where
        lookup' n = case f of
          DInstance _ qual (Spanned _ c) _ _ -> do
            ck <- either (const Nothing) Just (instanceClass ctx path qual c)
            ci <- Map.lookup ck (clsClasses (ctxEnv ctx))
            lookup n (ciMethods ci)
          _ -> Nothing

-- | The methods of an instance, each as a function declaration (spec
-- 4.6): one written as a value, @m = e@ or @m: Function\<A, R\> = e@,
-- is the declaration with the parameters of the class's signature, or
-- of its own function type, whose body applies @e@ to them. One that
-- names no method of the class, is marked secret, or is annotated
-- with something other than a function type is left as it is, for
-- the check of the instance to report.
instanceMethodDecls :: [(Text, MethodInfo)] -> [Decl] -> [Decl]
instanceMethodDecls methods = map asFunction
  where
    asFunction d@(Decl dsp df) = case df of
      DValueW n Public ann w e
        | Just mi <- lookup n methods,
          Just (pts, rt) <- signature (length (miParams mi)) ann,
          Just (ps, body) <- functionOfValue (length pts) e ->
            let typed = [Param psp (PPositional v Public pt) | (Param psp (PPositional v _ _), pt) <- zip ps pts]
             in Decl dsp (DFunction n [] typed rt w body)
      _ -> d
    signature arity ann = case ann of
      Nothing -> Just (replicate arity Nothing, Nothing)
      Just (SType _ (SFunction pts r)) -> Just (map Just pts, Just r)
      Just _ -> Nothing

-- Specialization (spec 4.6) ---------------------------------------------------

-- | Make every declaration that is not generic refer, wherever it
-- refers to a generic one at concrete types, to that declaration
-- specialized at them, making the specializations it needs.
specializeAll :: Ctx -> TC ()
specializeAll ctx = do
  decls <- gets stDecls
  -- Only a declaration that refers to a generic one at some types has
  -- anything to rewrite; most refer to none, and are left as they are.
  sequence_
    [ rewriteDecl ctx [] k cd
    | (k, cd) <- Map.toList decls,
      any isInstRef (universeCore (cdCore cd)),
      not (isTemplate cd)
    ]
  where
    isInstRef c = case coreF c of
      CVar (InstRef {}) -> True
      _ -> False

-- | The entry module's public declarations with a class bound, at each
-- choice of instances for their bounded type parameters: what the CLI
-- may invoke them at (spec 11.2).
specializeEntry :: Ctx -> [LoadedModule] -> TC ()
specializeEntry ctx lms =
  sequence_
    [ do
        r <- tryDemandDecl ctx key
        case r of
          Just cd
            | isTemplate cd ->
                sequence_
                  [ () <$ recoverTC (ensureSpec ctx [] key inst)
                  | inst <- take 64 (choices [(v, candidates b) | (v, b) <- Map.toList (cdBounds cd), dictBound b])
                  ]
          _ -> pure ()
    | lm <- lms,
      Decl _ df <- moduleDecls (lmModule lm),
      n <- case df of
        DFunction n' _ _ _ _ _ -> [n']
        DValue n' _ _ _ -> [n']
        _ -> [],
      n `Set.notMember` moduleInternal (lmModule lm),
      let key = (lmPath lm, n)
    ]
  where
    heads ck = Map.findWithDefault [] ck (instanceHeads ctx)
    -- The types the CLI may instantiate a variable with the bound at:
    -- those with an instance of each of its classes, orderable or not.
    candidates b =
      [ t
      | t <- nub (concat [partHeads p' | p' <- boundParts b]),
        all (\p' -> boundHolds ctx (progEntry (ctxProg ctx)) p' t) (boundParts b)
      ]
    partHeads p' = case p' of
      BoundClass c -> heads (classKey c)
      BoundNamed BOrderable -> [TyNumber, TyString] <> heads orderableKey
      _ -> []
    choices [] = [[]]
    choices ((v, ts) : rest) = [(v, t) : more | t <- ts, more <- choices rest]

-- | Rewrite a declaration's references to generic declarations.
rewriteDecl :: Ctx -> [Key] -> Key -> CoreDecl -> TC ()
rewriteDecl ctx depth key cd = do
  let refs = nub [(p, n, inst) | CVar (InstRef p n inst) <- map coreF (universeCore (cdCore cd))]
  targets <-
    mapM
      ( \(p, n, inst) ->
          (,) (p, n, inst)
            <$> if p == builtinClassModule
              then resolveBuiltinOp ctx depth n inst
              else uncurry TopRef <$> resolveInst ctx depth (p, n) inst
      )
      refs
  let replace c@(Core sp cf) = case cf of
        CVar (InstRef p n inst) | Just r <- lookup (p, n, inst) targets -> Core sp (CVar r)
        _ -> c
  modify (\s -> s {stDecls = Map.insert key cd {cdCore = transformCore replace (cdCore cd)} (stDecls s)})

-- | The declaration a reference to a generic declaration at concrete
-- types runs: a method's, that of the instance for the type, or its
-- default specialized; any other's, itself specialized.
resolveInst :: Ctx -> [Key] -> Key -> [(Text, Type)] -> TC Key
resolveInst ctx depth key@(p, n) inst
  | not (all (isGround . snd) inst) =
      abort (diag ETypeBound NoSpan ("internal: '" <> n <> "' is referred to at a type that is not concrete"))
  | Nothing <- methodDeclAst ctx key = do
      -- A declaration that orders nothing by an instance runs as it is.
      cd <- demandDecl ctx key
      if isTemplate cd then ensureSpec ctx depth key inst else pure key
  | Just (True, _) <- methodDeclAst ctx key,
    Just (ck, ci) <- classOfMethod,
    [(_, t)] <- inst =
      case instanceMatch ctx Nothing ck t of
        Nothing -> abort (diag ETypeBound NoSpan ("there is no instance " <> snd ck <> "<" <> renderType t <> ">"))
        Just (ii, sub)
          | n `elem` [m | Decl _ (DFunction m _ _ _ _ _) <- iiDecls ii] -> instanceMethod ctx depth ii sub n
          | isJust (lookup n (ciMethods ci) >>= miDefault) -> ensureSpec ctx depth (p, n <> "#default") inst
          | otherwise -> abort (diag ETypeInstance (iiSpan ii) ("the instance does not define '" <> n <> "'"))
  | otherwise = ensureSpec ctx depth key inst
  where
    classOfMethod =
      listToMaybe
        [ (ck, ci)
        | (ck@(cp, _), ci) <- Map.toList (clsClasses (ctxEnv ctx)),
          cp == p,
          isJust (lookup n (ciMethods ci))
        ]

-- | The key of a generic declaration specialized at concrete types,
-- making the specialization the first time it is asked for.
ensureSpec :: Ctx -> [Key] -> Key -> [(Text, Type)] -> TC Key
ensureSpec ctx depth key@(p, n) inst = do
  let key' = (p, specName n inst)
  done <- gets (Map.member key' . stDecls)
  if done
    then pure key'
    else do
      cd <- demandDecl ctx key
      -- The specializations that led here, innermost first. The one
      -- that keeps coming back at larger types is the one to blame:
      -- the declaration among them made most often, the outermost of
      -- those on a tie.
      when (length depth > 32) $ do
        let chain = key : depth
            counts = Map.fromListWith (+) [(k, 1 :: Int) | k <- chain]
            most = maximum (Map.elems counts)
            culprit = last [k | k <- chain, Map.findWithDefault 0 k counts == most]
        ccd <- demandDecl ctx culprit
        abort (diag ETypeBound (coreSpan (cdCore ccd)) ("'" <> displayName (snd culprit) <> "' calls itself, through its instances, at ever larger types, so it is never specialized at all of them; call it at the types it is given"))
      let vs = map fst inst
          sub = applySubst (Map.fromList inst)
          -- A recursive call refers to the declaration itself, at the
          -- types it is specialized at (spec 4.3: a recursive call is
          -- not generalized).
          self c@(Core sp cf) = case cf of
            CVar (TopRef p' n') | (p', n') == key -> Core sp (CVar (TopRef p (specName n inst)))
            _ -> c
          cd' =
            cd
              { cdTypeVars = filter (`notElem` vs) (cdTypeVars cd),
                cdType = sub (cdType cd),
                cdCore = transformCore self (substCoreTypes inst (cdCore cd)),
                cdParams = fmap (substParams sub) (cdParams cd),
                cdBounds = Map.withoutKeys (cdBounds cd) (Set.fromList vs)
              }
      -- Recorded before its references are followed, so that one that
      -- comes back to it finds it.
      modify (\s -> s {stDecls = Map.insert key' cd' (stDecls s)})
      rewriteDecl ctx (key : depth) key' cd'
      pure key'
  where
    -- A default method is reported by its own name.
    displayName = fst . T.breakOn "#default"
    substParams sub sp =
      sp
        { spPositional = [(x, sub t) | (x, t) <- spPositional sp],
          spVariadic = fmap (fmap sub) (spVariadic sp),
          spKeywords = [(x, sub t) | (x, t) <- spKeywords sp]
        }

-- | A core expression and everything in it.
universeCore :: Core -> [Core]
universeCore c = c : concatMap universeCore (coreChildren c)

-- | A built-in order operation -- @sort@, @sort_by@, @compare@ or an
-- ordering operator -- at a concrete type (spec 4.6): the built-in
-- itself for a type the language orders, and otherwise the operation
-- ordering by the @compare@ of the type's instance.
resolveBuiltinOp :: Ctx -> [Key] -> Text -> [(Text, Type)] -> TC VarRef
resolveBuiltinOp ctx depth op inst = case inst of
  [(_, t)]
    | nativeOrderable t -> case op of
        _ | op `elem` ["sort", "sort_by", "compare"] -> pure (BuiltinRef op)
        _ -> synthesize builtinClassModule t (\a b -> Core NoSpan (CBin (primOf op) a b))
    | Just (ii, sub) <- instanceMatch ctx Nothing orderableKey t -> do
        cmpKey <- instanceMethod ctx depth ii sub "compare"
        let cmp = Core NoSpan (CVar (uncurry TopRef cmpKey))
            call f args = Core NoSpan (CApp f args [])
        case op of
          "compare" -> pure (uncurry TopRef cmpKey)
          "sort" -> synthesizeWith (iiModule ii) ["xs"] (TyFun [TyArray t] (TyArray t)) (\args -> call (builtin "%sort_with") (args <> [cmp]))
          "sort_by" -> synthesizeWith (iiModule ii) ["xs", "key"] (TyFun [TyArray TyAny, TyFun [TyAny] t] (TyArray TyAny)) (\args -> call (builtin "%sort_by_with") (args <> [cmp]))
          _ -> synthesize (iiModule ii) t (\a b -> Core NoSpan (CBin (primOf op) (call cmp [a, b]) (Core NoSpan (CNumber 0))))
    | otherwise -> abort (diag ETypeBound NoSpan ("there is no instance orderable<" <> renderType t <> ">"))
  _ -> abort (diag ETypeBound NoSpan ("internal: '" <> op <> "' is ordered at no one type"))
  where
    builtin b = Core NoSpan (CVar (BuiltinRef b))
    local x = Core NoSpan (CVar (LocalRef x))
    primOf o = case o of
      "<" -> PLt
      "<=" -> PLe
      ">" -> PGt
      _ -> PGe
    synthesize :: FilePath -> Type -> (Core -> Core -> Core) -> TC VarRef
    synthesize path t mk =
      synthesizeWith path ["a", "b"] (TyFun [t, t] TyBool) (\args -> case args of
        [a, b] -> mk a b
        _ -> Core NoSpan CNull)
    -- A declaration made for the operation at the type, under a name
    -- no source can write, once.
    synthesizeWith :: FilePath -> [Text] -> Type -> ([Core] -> Core) -> TC VarRef
    synthesizeWith path ps ty mk = do
      let t = maybe TyAny snd (listToMaybe inst)
          key = (path, "%" <> op <> "<" <> renderType t <> ">")
          params = case ty of
            TyFun pts _ -> StaticParams (zip ps pts) Nothing [] []
            _ -> StaticParams [] Nothing [] []
          lam = Lam op path ps Nothing [] (mk (map local ps)) ty [] Nothing
      done <- gets (Map.member key . stDecls)
      unless done $
        modify (\s -> s {stDecls = Map.insert key (CoreDecl path (snd key) [] ty (Core NoSpan (CLam lam)) (Just params) Map.empty) (stDecls s)})
      pure (uncurry TopRef key)

-- | The declaration a method of an instance runs as, at the types its
-- type parameters take: the method as written, or, for a parametric
-- instance whose method orders or calls by them, specialized there.
instanceMethod :: Ctx -> [Key] -> InstanceInfo -> Map Text Type -> Text -> TC Key
instanceMethod ctx depth ii sub n = do
  let key = implKey ii n
  cd <- demandDecl ctx key
  if isTemplate cd
    then ensureSpec ctx depth key [(v, t) | (v, Just b) <- iiParams ii, dictBound b, Just t <- [Map.lookup v sub]]
    else pure key

-- | The types each class has an instance for that the CLI can name
-- (spec 11.2): those of the instances that are not parametric, and
-- each a parametric one gives with one of those, a built-in base type
-- or Number or String put in for each of its type parameters -- one
-- level deep, since a parametric instance gives types without end.
instanceHeads :: Ctx -> Map Key [Type]
instanceHeads ctx =
  Map.map nub . Map.fromListWith (flip (<>)) $
    [(iiClass ii, [iiHead ii]) | ii <- plain]
      <> [ (iiClass ii, [t])
         | ii <- parametric,
           sub <- take 32 (choices [(v, base) | (v, _) <- iiParams ii]),
           let t = applySubst (Map.fromList sub) (iiHead ii),
           isJust (instanceMatch ctx Nothing (iiClass ii) t)
         ]
  where
    instances = clsInstances (ctxEnv ctx)
    plain = [ii | ii <- instances, null (iiParams ii)]
    parametric = [ii | ii <- instances, not (null (iiParams ii))]
    base = nub ([TyNumber, TyString, TyBool] <> map iiHead plain)
    choices [] = [[]]
    choices ((v, ts) : rest) = [(v, t) : more | t <- ts, more <- choices rest]
