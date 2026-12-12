{-# LANGUAGE OverloadedStrings #-}

-- | Queries over a program's classes and instances (spec 4.6) as
-- elaboration reads them: which class a name or a bound refers to,
-- what a class entails, and whether a type has an instance of it.
module Language.Lask.Elaborate.ClassEnv
  ( holdsAt,
    classNamed,
    classDeclAst,
    superBound,
    classSuper,
    classRefOf,
    classHolds,
    boundHolds,
    instanceFor,
    instanceMatch,
    matchHead,
    headsOverlap,
    importClosure,
  )
where

import Control.Monad (foldM)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Language.Lask.Elaborate.Monad
import Language.Lask.Lexer.Token (Spanned (..))
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Module.Resolve (GlobalScope (..), ValueTarget (..), namespaceMember)
import Language.Lask.Span (Span (..))
import Language.Lask.Syntax.AST
import Language.Lask.Types

-- | 'holds', seen from a module: a type is orderable by an instance in
-- effect there as well (spec 4.6).
holdsAt :: Ctx -> FilePath -> NamedBound -> Type -> Bool
holdsAt ctx path nb t =
  holds ctx nb t || (nb == BOrderable && isJust (instanceFor ctx (Just path) orderableKey t))

-- | The class a bound names, by its module and name, where it names
-- one: a name in scope, or a member of a namespace.
classNamed :: Ctx -> FilePath -> Maybe Text -> Text -> Maybe Key
classNamed ctx path q n = do
  gs <- Map.lookup path (ctxScopes ctx)
  key <- case q of
    Nothing -> case Map.lookup n (gsValues gs) of
      Just (VTopLevel p n') -> Just (p, n')
      _ -> Nothing
    Just ns -> do
      m <- Map.lookup ns (gsNamespaces gs)
      pure (namespaceMember (ctxScopes ctx) m n)
  key <$ classDeclAst ctx key

-- | A class declaration as written.
classDeclAst :: Ctx -> Key -> Maybe (Span, TypeParam, [ClassMethod])
classDeclAst ctx key = Map.lookup key (ctxClassDecls ctx)

-- | What a class's type parameter is bounded by, where that is a named
-- bound or a class.
superBound :: Ctx -> FilePath -> SBound -> Maybe (Either NamedBound Key)
superBound ctx p b = case b of
  SBoundNamed (Spanned _ n) -> case namedBoundFromText n of
    Just nb -> Just (Left nb)
    Nothing -> Right <$> classNamed ctx p Nothing n
  SBoundQualified (Spanned _ q) (Spanned _ n) -> Right <$> classNamed ctx p (Just q) n
  SBoundClass cp cn -> Just (Right (cp, cn))
  SBoundType _ -> Nothing
  SBoundAll _ -> Nothing

-- | The superclass of a class, as its type parameter's bound names it.
classSuper :: Ctx -> Key -> Maybe (Either NamedBound Key)
classSuper _ key | key == orderableKey = Just (Left BComparable)
classSuper ctx key@(p, _) = do
  (_, TypeParam _ mb, _) <- classDeclAst ctx key
  mb >>= superBound ctx p

-- | A class where it is a bound (spec 4.6), with what it entails along
-- its chain of superclasses. A chain that comes back to a class is cut
-- there; the check of the class reports it.
classRefOf :: Ctx -> Key -> ClassRef
classRefOf ctx = go []
  where
    go seen key@(p, n) = case classSuper ctx key of
      Just (Left nb) -> ClassRef p n (namedClosure nb) []
      Just (Right k)
        | k `notElem` (key : seen) ->
            let r = go (key : seen) k
             in ClassRef p n (crEntailsNamed r) (k : crSupers r)
      _ -> ClassRef p n [] []
    namedClosure nb = [b | b <- [minBound .. maxBound], boundEntails (BoundNamed nb) b]

-- | Whether a type has an instance of a class (spec 4.6), seen from a
-- module: a type parameter in scope by what its bound entails, and a
-- concrete type by an instance in effect there.
classHolds :: Ctx -> FilePath -> ClassRef -> Type -> Bool
classHolds ctx path c t = case t of
  TyVar v -> maybe False (`entailsBound` BoundClass c) (boundOf ctx v)
  _ -> isJust (instanceFor ctx (Just path) (classKey c) t)

-- | 'satisfiesBound', with the program's instances.
boundHolds :: Ctx -> FilePath -> Bound -> Type -> Bool
boundHolds ctx path b t = case b of
  BoundClass c -> classHolds ctx path c t
  BoundNamed nb -> holdsAt ctx path nb t
  BoundAll bs -> all (\b' -> boundHolds ctx path b' t) bs
  _ -> satisfiesBound (boundOf ctx) b t

-- | The instance of a class for a type: one in effect in the given
-- module -- declared there or in a module it imports, directly or not
-- -- or, without one, anywhere in the program.
instanceFor :: Ctx -> Maybe FilePath -> Key -> Type -> Maybe InstanceInfo
instanceFor ctx from cls t = fst <$> instanceMatch ctx from cls t

-- | 'instanceFor', with the types the type parameters of a parametric
-- instance take for the type (spec 4.6). Its type is matched against
-- the instance's, and each type a parameter takes has to satisfy the
-- parameter's bound in turn: a part of the type, so the search ends.
instanceMatch :: Ctx -> Maybe FilePath -> Key -> Type -> Maybe (InstanceInfo, Map Text Type)
instanceMatch ctx from cls t =
  listToMaybe
    [ (ii, sub)
    | ii <- clsInstances (ctxEnv ctx),
      iiClass ii == cls,
      maybe True (\p -> iiModule ii `Set.member` importClosure (ctxProg ctx) p) from,
      Just sub <- [matchHead (map fst (iiParams ii)) (iiHead ii) t],
      and
        [ boundHolds ctx (fromMaybe (iiModule ii) from) b (Map.findWithDefault TyAny v sub)
        | (v, Just b) <- iiParams ii
        ]
    ]

-- | Match a type against the type of an instance, whose variables
-- among the given ones stand for any type: the types they stand for.
matchHead :: [Text] -> Type -> Type -> Maybe (Map Text Type)
matchHead vars pat0 t0 = go pat0 t0 Map.empty
  where
    go pat t sub = case pat of
      TyVar v
        | v `elem` vars -> case Map.lookup v sub of
            Just u -> if u == t then Just sub else Nothing
            Nothing -> Just (Map.insert v t sub)
      _ -> case (pat, t) of
        (TyArray a, TyArray b) -> go a b sub
        (TyMap ka a, TyMap kb b) -> go ka kb sub >>= go a b
        (TyAsync a, TyAsync b) -> go a b sub
        (TyRecord fa, TyRecord fb)
          | Map.keysSet fa == Map.keysSet fb,
            map fieldOptional (Map.elems fa) == map fieldOptional (Map.elems fb) ->
              foldM (\s' (x, y) -> go (fieldType x) (fieldType y) s') sub (zip (Map.elems fa) (Map.elems fb))
        (TyFun ps r, TyFun qs r')
          | length ps == length qs -> foldM (\s' (x, y) -> go x y s') sub (zip (ps <> [r]) (qs <> [r']))
        _
          | pat == t -> Just sub
          | otherwise -> Nothing

-- | Whether two instances' types have a type in common (spec 4.6):
-- each one's variables among the given ones may stand for any type.
headsOverlap :: [Text] -> Type -> [Text] -> Type -> Bool
headsOverlap vs a ws b = isJust (unify (applySubst ren a) b Map.empty)
  where
    ren = Map.fromList [(v, TyVar (v <> "'")) | v <- vs]
    free = Set.fromList (map (<> "'") vs <> ws)
    walk sub t = case t of
      TyVar v | Just u <- Map.lookup v sub -> walk sub u
      _ -> t
    unify x0 y0 sub =
      let x = walk sub x0
          y = walk sub y0
       in case (x, y) of
            (TyVar v, _) | v `Set.member` free -> if x == y then Just sub else Just (Map.insert v y sub)
            (_, TyVar w) | w `Set.member` free -> Just (Map.insert w x sub)
            (TyArray p, TyArray q) -> unify p q sub
            (TyMap kp p, TyMap kq q) -> unify kp kq sub >>= unify p q
            (TyAsync p, TyAsync q) -> unify p q sub
            (TyRecord fa, TyRecord fb)
              | Map.keysSet fa == Map.keysSet fb,
                map fieldOptional (Map.elems fa) == map fieldOptional (Map.elems fb) ->
                  foldM (\s' (f1, f2) -> unify (fieldType f1) (fieldType f2) s') sub (zip (Map.elems fa) (Map.elems fb))
            (TyFun ps r, TyFun qs r')
              | length ps == length qs -> foldM (\s' (p', q') -> unify p' q' s') sub (zip (ps <> [r]) (qs <> [r']))
            _
              | x == y -> Just sub
              | otherwise -> Nothing

-- | A module and every module it imports, directly or not.
importClosure :: Program -> FilePath -> Set FilePath
importClosure prog = go Set.empty . pure
  where
    go seen [] = seen
    go seen (p : rest)
      | p `Set.member` seen = go seen rest
      | otherwise =
          go (Set.insert p seen) (maybe [] (Map.elems . lmImportKeys) (Map.lookup p (progModules prog)) <> rest)
