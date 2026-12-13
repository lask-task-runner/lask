{-# LANGUAGE OverloadedStrings #-}

-- | Inference of the types of parameters written without an
-- annotation (spec 4.3): inference variables, the uses that constrain
-- them, and what they are solved to.
module Language.Lask.Elaborate.Infer
  ( inferActive,
    newInferVar,
    zonk,
    zonkWith,
    openVar,
    hasInfer,
    modifyVar,
    addUse,
    addLower,
    addVarBound,
    addDispatch,
    refineVar,
    conformsM,
    constrain,
    holdsM,
    satisfiesBoundM,
    classHoldsM,
    emptyLiteral,
    reduceByInstance,
    currentModule,
    unifyM,
    shapeAs,
    cannotTell,
    meetType,
    needsInference,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (foldM, when, zipWithM)
import Control.Monad.State.Strict (gets, modify)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Language.Lask.Elaborate.Monad
import Language.Lask.Elaborate.ClassEnv
import Language.Lask.Elaborate.Types
import Language.Lask.ErrorCode
import Language.Lask.Module.Loader (Program (..))
import Language.Lask.Span (Span (..))
import Language.Lask.Syntax.AST
import Language.Lask.Types

-- | Whether a check is finding the types of parameters right now.
inferActive :: TC Bool
inferActive = gets (not . Map.null . stInfer)

-- | A fresh inference variable for a part of the type of @origin@.
newInferVar :: Text -> TC Type
newInferVar origin = do
  n <- gets stInferNext
  let v = "?" <> origin <> "%" <> tshowInt n
  modify $ \s ->
    s
      { stInferNext = n + 1,
        stInfer = Map.insert v (IVar origin n Nothing [] [] [] Nothing) (stInfer s)
      }
  pure (TyVar v)

-- | A type with the shapes found so far put in for their variables.
zonk :: Type -> TC Type
zonk t = do
  vs <- gets stInfer
  pure (zonkWith vs t)

zonkWith :: Map Text IVar -> Type -> Type
zonkWith vs = go (0 :: Int)
  where
    go d t
      | d > 64 = t
      | otherwise = case t of
          TyVar v
            | Just iv <- Map.lookup v vs, Just sh <- ivShape iv -> go (d + 1) sh
          TyArray e -> TyArray (go d e)
          TyMap k e -> TyMap (go d k) (go d e)
          TyAsync e -> TyAsync (go d e)
          TyRecord fs -> TyRecord (Map.map (\f -> f {fieldType = go d (fieldType f)}) fs)
          TyFun ps r -> TyFun (map (go d) ps) (go d r)
          TyUnion ts -> case map (go d) ts of
            (u : us) -> mkUnion u us
            [] -> t
          _ -> t

-- | The inference variable a type is, when it is one with no shape.
openVar :: Map Text IVar -> Type -> Maybe Text
openVar vs t = case zonkWith vs t of
  TyVar v | isInferVar v, Just iv <- Map.lookup v vs, isNothing (ivShape iv) -> Just v
  _ -> Nothing

hasInfer :: Type -> Bool
hasInfer = any isInferVar . typeVars

modifyVar :: Text -> (IVar -> IVar) -> TC ()
modifyVar v f = modify (\s -> s {stInfer = Map.adjust f v (stInfer s)})

addUse :: Span -> Text -> Type -> TC ()
addUse sp v u = modifyVar v (\iv -> iv {ivUppers = ivUppers iv <> [(sp, u)]})

-- | A value of a type put where the variable is. Null joins with any
-- type (spec 4.3) and says nothing of it.
addLower :: Text -> Type -> TC ()
addLower v t
  | t == TyNull || hasInfer t = pure ()
  | otherwise = modifyVar v (\iv -> iv {ivLowers = nub (ivLowers iv <> [t])})

addVarBound :: Text -> Bound -> TC ()
addVarBound v nb = modifyVar v (\iv -> iv {ivBounds = nub (ivBounds iv <> [nb])})

-- | The scrutinee of a case with type heads (spec 4.3): a use at Any,
-- and the variable is to be a type that can be dispatched on.
addDispatch :: Span -> Text -> TC ()
addDispatch sp v = do
  addUse sp v TyAny
  modifyVar v (\iv -> iv {ivDispatch = ivDispatch iv <|> Just sp})

-- | Give an open variable a shape. The uses it had are uses of the
-- shape now, and a variable it is made the same as takes its bounds.
refineVar :: Ctx -> Text -> Type -> TC ()
refineVar ctx v sh = do
  vs <- gets stInfer
  let sh' = zonkWith vs sh
  case Map.lookup v vs of
    Just iv
      | isNothing (ivShape iv),
        v `notElem` typeVars sh' -> do
          modifyVar v (\i -> i {ivShape = Just sh', ivUppers = [], ivBounds = [], ivLowers = []})
          mapM_ (\(sp, u) -> constrain ctx sp sh' u) (ivUppers iv)
          case openVar vs sh' of
            Just w -> do
              mapM_ (addVarBound w) (ivBounds iv)
              mapM_ (addLower w) (ivLowers iv)
              mapM_ (\dsp -> modifyVar w (\i -> i {ivDispatch = ivDispatch i <|> Just dsp})) (ivDispatch iv)
            Nothing -> pure ()
    _ -> pure ()

-- | Conformance (spec 4.4) that, while parameter types are inferred,
-- takes a value whose type is still to be found as used at the type
-- it is placed at. Where the answer depends on what is not known yet,
-- it is yes: the check made with the inferred types decides.
conformsM :: Ctx -> Span -> Type -> Type -> TC Bool
conformsM ctx sp t u = do
  active <- inferActive
  if active then constrain ctx sp t u else pure (conforms ctx t u)

constrain :: Ctx -> Span -> Type -> Type -> TC Bool
constrain ctx sp a0 e0 = do
  vs <- gets stInfer
  let a = zonkWith vs a0
      e = zonkWith vs e0
  if conforms ctx a e
    then pure True
    else
      if not (hasInfer a || hasInfer e)
        then pure False
        else case (openVar vs a, openVar vs e) of
          (Just v, Just w)
            | v == w -> pure True
            | otherwise -> True <$ refineVar ctx v (TyVar w)
          (Just v, Nothing)
            | hasInfer e -> True <$ refineVar ctx v e
            | otherwise -> True <$ addUse sp v e
          -- A value placed where a parameter's type is: that says what
          -- may be passed, not what the parameter is, unless nothing
          -- else does.
          (Nothing, Just w) -> True <$ addLower w a
          _ -> structural a e
  where
    both x y = (&&) <$> constrain ctx sp x y <*> constrain ctx sp y x
    structural a e = case (a, e) of
      (TyUnion ms, _) -> and <$> mapM (\m -> constrain ctx sp m e) ms
      (TyArray x, TyArray y) -> both x y
      -- A key type is the same on both sides (4.4).
      (TyMap kx x, TyMap ky y) -> (&&) <$> both kx ky <*> both x y
      (TyAsync x, TyAsync y) -> both x y
      (TyRecord fa, TyRecord fe)
        | Map.keysSet fa == Map.keysSet fe,
          map fieldOptional (Map.elems fa) == map fieldOptional (Map.elems fe) ->
            and <$> zipWithM both (map fieldType (Map.elems fa)) (map fieldType (Map.elems fe))
      (TyFun ps r, TyFun qs r')
        | length ps == length qs ->
            and <$> sequence (zipWith both ps qs <> [both r r'])
      (_, TyUnion us) -> case filter (sameHead a) us of
        [u] -> constrain ctx sp a u
        _ -> pure (hasInfer a)
      _ -> pure False
    sameHead x y = case (x, y) of
      (TyArray _, TyArray _) -> True
      (TyMap _ _, TyMap _ _) -> True
      (TyAsync _, TyAsync _) -> True
      (TyRecord _, TyRecord _) -> True
      (TyFun _ _, TyFun _ _) -> True
      _ -> False

-- | A named predicate (spec 4.4), where a value whose type is still to
-- be found is taken as needing it.
holdsM :: Ctx -> NamedBound -> Type -> TC Bool
holdsM ctx nb t0 = do
  active <- inferActive
  path <- currentModule ctx
  if not active
    then pure (holdsAt ctx path nb t0)
    else do
      vs <- gets stInfer
      let t = zonkWith vs t0
          open = [v | v <- typeVars t, Just _ <- [openVar vs (TyVar v)]]
          ok =
            satisfiesNamed (\v -> if v `elem` open then Just (BoundNamed nb) else boundOf ctx v) nb t
              || holdsAt ctx path nb t
      when ok (mapM_ (`addVarBound` BoundNamed nb) open)
      if ok || nb /= BOrderable || not (hasInfer t)
        then pure ok
        else fromMaybe False <$> reduceByInstance ctx orderableKey t

-- | 'satisfiesBound', with 'holdsM' and 'conformsM'.
satisfiesBoundM :: Ctx -> Span -> Bound -> Type -> TC Bool
satisfiesBoundM ctx sp b t = case b of
  BoundNamed nb -> holdsM ctx nb t
  BoundType u -> conformsM ctx sp t u
  BoundClass c -> classHoldsM ctx c t
  BoundAll bs -> and <$> mapM (\b' -> satisfiesBoundM ctx sp b' t) bs

-- | 'classHolds', where a value whose type is still to be found is
-- taken as needing the class (spec 4.3), and one whose type is found
-- only in part is left to the check made with the inferred types.
classHoldsM :: Ctx -> ClassRef -> Type -> TC Bool
classHoldsM ctx c t0 = do
  active <- inferActive
  vs <- gets stInfer
  path <- currentModule ctx
  let t = zonkWith vs t0
  case openVar vs t of
    Just v | active -> True <$ addVarBound v (BoundClass c)
    _
      | active && hasInfer t -> fromMaybe True <$> reduceByInstance ctx (classKey c) t
      | otherwise -> pure (classHolds ctx path c t)

-- | A literal with nothing in it, @[]@ or @{}@, whose type is the one
-- its position gives it (spec 4.3), when something gives one.
emptyLiteral :: Expr -> Bool
emptyLiteral e = case exprF e of
  EArray [] -> True
  EObject [] -> True
  _ -> False

-- | A type still found only in part, which a parametric instance's type
-- matches (spec 4.6): it has the class when the parts the instance's
-- type parameters stand for satisfy their bounds, so a parameter whose
-- type is still to be found takes those bounds (4.3). Nothing when no
-- instance in effect matches it yet.
reduceByInstance :: Ctx -> Key -> Type -> TC (Maybe Bool)
reduceByInstance ctx cls t = do
  path <- currentModule ctx
  case [ (ii, sub)
       | ii <- clsInstances (ctxEnv ctx),
         iiClass ii == cls,
         not (null (iiParams ii)),
         iiModule ii `Set.member` importClosure (ctxProg ctx) path,
         Just sub <- [matchHead (map fst (iiParams ii)) (iiHead ii) t]
       ] of
    [(ii, sub)] ->
      Just . and
        <$> sequence
          [ satisfiesBoundM ctx NoSpan b (Map.findWithDefault TyAny v sub)
          | (v, Just b) <- iiParams ii
          ]
    _ -> pure Nothing

-- | The module of the declaration being elaborated.
currentModule :: Ctx -> TC FilePath
currentModule ctx = gets (maybe (progEntry (ctxProg ctx)) fst . listToMaybe . stCurrent)

-- | 'unifyOrFail', where an argument whose type is still to be found
-- takes the shape the callee's parameter gives it (spec 4.3): an
-- @Array<T>@ parameter makes it an array of a variable still to be
-- found in turn.
unifyM :: Ctx -> Span -> Type -> Type -> Subst -> TC Subst
unifyM ctx sp pat0 actual0 s0 = do
  active <- inferActive
  if not active || not (hasInfer pat0 || hasInfer actual0)
    then unifyOrFail sp pat0 actual0 s0
    else go pat0 actual0 s0
  where
    calleeVars p = [v | v <- typeVars p, not (isInferVar v), not (v `Set.member` ctxTypeVars ctx)]
    go pat actual s = do
      vs <- gets stInfer
      let p = zonkWith vs pat
          a = zonkWith vs actual
      case p of
        TyVar v
          | isInferVar v -> pure s
          | otherwise -> case Map.lookup v s of
              Nothing -> pure (Map.insert v a s)
              Just b -> do
                b' <- zonk b
                if b' == a
                  then pure s
                  else do
                    ok <- constrain ctx sp a b'
                    if ok then pure s else unifyOrFail sp p a s
        _
          | Just w <- openVar vs a ->
              if null (calleeVars p)
                then s <$ constrain ctx sp a p
                else case p of
                  TyUnion ms ->
                    pure (foldl (\acc m -> case m of TyVar u | not (Map.member u acc) -> Map.insert u a acc; _ -> acc) s ms)
                  _ -> do
                    sh <- freshShape (maybe w ivOrigin (Map.lookup w vs)) p
                    refineVar ctx w sh
                    go p sh s
          | otherwise -> case (p, a) of
              (TyArray x, TyArray y) -> go x y s
              (TyMap kx x, TyMap ky y) -> go kx ky s >>= go x y
              (TyAsync x, TyAsync y) -> go x y s
              (TyRecord fp, TyRecord fa)
                | Map.keysSet fp == Map.keysSet fa ->
                    foldM (\acc (x, y) -> go (fieldType x) (fieldType y) acc) s (zip (Map.elems fp) (Map.elems fa))
              (TyFun ps r, TyFun qs r')
                | length ps == length qs -> do
                    s' <- foldM (\acc (x, y) -> go x y acc) s (zip ps qs)
                    go r r' s'
              _
                | hasInfer p || hasInfer a -> pure s
                | otherwise -> unifyOrFail sp p a s
    -- The shape of a pattern, with a fresh variable for each of its
    -- variables.
    freshShape origin t = case t of
      TyVar _ -> newInferVar origin
      TyArray e -> TyArray <$> freshShape origin e
      TyMap k e -> TyMap <$> freshShape origin k <*> freshShape origin e
      TyAsync e -> TyAsync <$> freshShape origin e
      TyRecord fs -> TyRecord <$> traverse (\f -> (\ft -> f {fieldType = ft}) <$> freshShape origin (fieldType f)) fs
      TyFun ps r -> TyFun <$> mapM (freshShape origin) ps <*> freshShape origin r
      _ -> pure t

-- | Give a value whose type is still to be found the shape its use
-- needs (an @Array@ iterated over, an @AsyncHandle@ awaited).
shapeAs :: Ctx -> Type -> (Type -> Type) -> TC Type
shapeAs ctx t ctor = do
  vs <- gets stInfer
  case openVar vs t of
    Just v -> do
      e <- newInferVar (maybe v ivOrigin (Map.lookup v vs))
      refineVar ctx v (ctor e)
      pure (ctor e)
    Nothing -> pure (zonkWith vs t)

-- | A field access, an index or a call on a value whose type is still
-- to be found does not say what the whole type is (spec 4.3).
cannotTell :: ErrorCode -> Span -> Text -> Type -> TC ()
cannotTell code sp what t = do
  vs <- gets stInfer
  case openVar vs t of
    Just v ->
      abort . diag code sp $
        what
          <> " does not say what the whole type of '"
          <> maybe v ivOrigin (Map.lookup v vs)
          <> "' is; annotate the parameter"
    Nothing -> pure ()

-- | The greatest type that conforms to both (spec 4.3): the one a
-- caller can pass the most values of.
meetType :: Ctx -> Type -> Type -> Maybe Type
meetType ctx a b
  | conforms ctx a b = Just a
  | conforms ctx b a = Just b
  | TyUnion ms <- a = members [m' | m <- ms, Just m' <- [meetType ctx m b]]
  | TyUnion ms <- b = members [m' | m <- ms, Just m' <- [meetType ctx a m]]
  | otherwise = Nothing
  where
    members [] = Nothing
    members (m : ms) = Just (mkUnion m ms)

-- | Whether a parameter's type is inferred (spec 4.3): a keyword
-- parameter with a default takes the default's type.
needsInference :: Param -> Bool
needsInference (Param _ f) = case f of
  PPositional _ _ Nothing -> True
  PVariadic _ Nothing -> True
  PKeyword _ _ Nothing Nothing -> True
  _ -> False
