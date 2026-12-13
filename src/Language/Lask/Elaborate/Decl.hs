{-# LANGUAGE OverloadedStrings #-}

-- | Top-level declarations as a reference sees them (spec 7.5): the
-- declaration a key names, its type, elaborated on demand or read from
-- its annotations alone while it is being elaborated (recursion) or
-- after it failed (14.3).
module Language.Lask.Elaborate.Decl
  ( lookupDeclAst,
    declType,
    declTypeBounds,
    headerType,
    writtenParams,
    demandOrStandIn,
    standIn,
    annotated,
  )
where

import Control.Monad.State.Strict (gets)
import Data.Maybe (isJust)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Core.AST
import Language.Lask.Elaborate.Knot (tryDemandDecl)
import Language.Lask.Elaborate.Monad
import Language.Lask.Elaborate.Types
import Language.Lask.Elaborate.Infer
import Language.Lask.Elaborate.Class
import Language.Lask.ErrorCode
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Syntax.AST
import Language.Lask.Types

lookupDeclAst :: Ctx -> Key -> Maybe Decl
lookupDeclAst ctx key@(path, name)
  | Just d <- Map.lookup key (ctxDeclOverride ctx) = Just d
  | Just d <- Map.lookup key (clsSynthetic (ctxEnv ctx)) = Just d
  | Just (_, d) <- methodDeclAst ctx key = Just d
  | otherwise = do
      lm <- Map.lookup path (progModules (ctxProg ctx))
      let match d = case declF d of
            DValue n _ _ _ -> n == name
            DFunction n _ _ _ _ _ -> n == name
            _ -> False
      case filter match (moduleDecls (lmModule lm)) of
        (d : _) -> Just d
        [] -> Nothing

-- | Type of a top-level declaration, elaborating it if needed. For
-- recursive references, falls back to the annotation-derived header
-- type.
declType :: Ctx -> Key -> TC Type
declType ctx key = snd <$> declTypeBounds ctx key

-- | 'declType', with the bounds of the declaration's type parameters.
declTypeBounds :: Ctx -> Key -> TC (Map Text Bound, Type)
declTypeBounds ctx key = do
  done <- gets stDecls
  case Map.lookup key done of
    Just cd -> pure (cdBounds cd, cdType cd)
    Nothing -> do
      active <- gets stActive
      if key `Set.member` active
        then (\(vs, t) -> (boundMap vs, t)) <$> headerType ctx key
        else (\cd -> (cdBounds cd, cdType cd)) <$> demandOrStandIn ctx key

-- | Header type from annotations only (recursion support).
headerType :: Ctx -> Key -> TC ([(Text, Maybe Bound)], Type)
headerType ctx key@(path, name) = case lookupDeclAst ctx key of
  Just (Decl sp f) -> do
   cycleOf <- gets (takeWhile (/= key) . stCurrent)
   -- Reached again through other declarations: every declaration of
   -- the cycle has its parameters written (spec 4.3), since what one
   -- of them is called with there would not be checked against the
   -- types its body is still to give them.
   case [k | k <- cycleOf <> [key | not (null cycleOf)], Just ps <- [lookupDeclAst ctx k >>= writtenParams], any needsInference ps] of
    (_, k) : _ ->
      abort . diag ETypeMismatch sp $
        "'"
          <> k
          <> "' is in a cycle of calls ("
          <> T.intercalate " -> " (map snd (key : reverse cycleOf <> [key]))
          <> "), so its parameters' types cannot be inferred from its body; annotate them"
    [] -> pure ()
   case f of
    DFunction _ tps ps (Just rt) _ _ -> do
      vs <- typeVarsOf ctx path tps
      let ctx' = withTypeVars vs ctx
      posTys <- paramHeaderTypes ctx' path ps
      (,) vs . TyFun posTys <$> typeFromS ctx' path rt
    DValue _ _ (Just t) _ -> (,) [] <$> typeFromS ctx path t
    -- A lambda with its return type written gives the type as a
    -- function declaration does (spec 6.1).
    DValue _ _ Nothing (Expr _ (ELambda tps ps (Just rt) _)) -> do
      vs <- typeVarsOf ctx path tps
      let ctx' = withTypeVars vs ctx
      posTys <- paramHeaderTypes ctx' path ps
      (,) vs . TyFun posTys <$> typeFromS ctx' path rt
    _ ->
      abort . diag ETypeMismatch sp $
        "recursive declaration '" <> name <> "' needs a return type annotation"
  Nothing -> missingDecl ctx ("declaration " <> name)

-- | The parameters a declaration writes: a function declaration's, or
-- those of the lambda a binding is (spec 6.1).
writtenParams :: Decl -> Maybe [Param]
writtenParams (Decl _ df) = case df of
  DFunction _ _ ps _ _ _ -> Just ps
  DValue _ _ _ (Expr _ (ELambda _ ps _ _)) -> Just ps
  _ -> Nothing

-- | 'demandDecl', or for a declaration that failed, what its
-- annotations alone say it is (spec 14.3): the declarations that use
-- it are still checked, so their own errors are reported too.
demandOrStandIn :: Ctx -> Key -> TC CoreDecl
demandOrStandIn ctx key = do
  r <- tryDemandDecl ctx key
  case r of
    Just cd -> pure cd
    Nothing -> recoverTC (standIn ctx key) >>= either (const dependencyFailed) (maybe dependencyFailed pure)

-- | What a declaration's annotations alone say it is, when they say
-- all of it: a function with its return type and the type of every
-- keyword parameter written, or a binding with its type written. Its
-- core is only a reference to it, never evaluated: a program with a
-- failed declaration does not run.
standIn :: Ctx -> Key -> TC (Maybe CoreDecl)
standIn ctx key@(path, name) = case lookupDeclAst ctx key of
  Just (Decl sp f) -> case f of
    DFunction _ tps ps (Just rt) _ _
      | annotated ps -> do
          vs <- typeVarsOf ctx path tps
          let ctx' = withTypeVars vs ctx
          params <- headerParams ctx' ps
          ret <- typeFromS ctx' path rt
          pure (Just (stub sp (map fst vs) (funType params ret) (Just params) (boundMap vs)))
    DValue _ _ Nothing (Expr _ (ELambda tps ps (Just rt) _))
      | annotated ps -> do
          vs <- typeVarsOf ctx path tps
          let ctx' = withTypeVars vs ctx
          params <- headerParams ctx' ps
          ret <- typeFromS ctx' path rt
          pure (Just (stub sp (map fst vs) (funType params ret) (Just params) (boundMap vs)))
    DValue _ _ (Just ann) rhs -> do
      t <- typeFromS ctx path ann
      case exprF rhs of
        ELambda _ ps _ _
          | annotated ps -> do
              params <- headerParams ctx ps
              pure (Just (stub sp [] t (Just params) Map.empty))
          | otherwise -> pure Nothing
        _ -> pure (Just (stub sp [] t Nothing Map.empty))
    _ -> pure Nothing
  Nothing -> pure Nothing
  where
    stub sp vs t params bounds = CoreDecl path name vs t (Core sp (CVar (TopRef path name))) params bounds
    funType params ret =
      TyFun (map snd (spPositional params) <> [TyArray e | Just (_, e) <- [spVariadic params]]) ret
    headerParams c = headerStaticParams c path

-- | Whether the annotations give the type of every parameter. One
-- without an annotation is typed by its default or by its uses (spec
-- 4.3), which only a body that checked can say (14.3).
annotated :: [Param] -> Bool
annotated ps = and [hasAnn f | Param _ f <- ps]
  where
    hasAnn f = case f of
      PPositional _ _ ann -> isJust ann
      PVariadic _ ann -> isJust ann
      PKeyword _ _ ann _ -> isJust ann
