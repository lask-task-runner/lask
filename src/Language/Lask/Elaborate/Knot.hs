-- | The entry points of "Language.Lask.Elaborate" that the modules it
-- imports call back into, under their own names: each goes through the
-- 'Knot' of the context, which "Language.Lask.Elaborate" ties.
module Language.Lask.Elaborate.Knot
  ( elabPredicate,
    infer,
    check,
    elabString,
    demandDecl,
    tryDemandDecl,
  )
where

import Language.Lask.Core.AST
import Language.Lask.Elaborate.Monad
import Language.Lask.Span (Span)
import Language.Lask.Syntax.AST
import Language.Lask.Types

elabPredicate :: Ctx -> FilePath -> Locals -> Type -> Expr -> TC Core
elabPredicate ctx = knotPredicate (ctxKnot ctx) ctx

infer :: Ctx -> FilePath -> Locals -> Expr -> TC (Core, Type)
infer ctx = knotInfer (ctxKnot ctx) ctx

check :: Ctx -> FilePath -> Locals -> Expr -> Type -> TC Core
check ctx = knotCheck (ctxKnot ctx) ctx

elabString :: Ctx -> FilePath -> Locals -> Span -> [TextPart] -> TC (Core, Type)
elabString ctx = knotString (ctxKnot ctx) ctx

demandDecl :: Ctx -> Key -> TC CoreDecl
demandDecl ctx = knotDemandDecl (ctxKnot ctx) ctx

tryDemandDecl :: Ctx -> Key -> TC (Maybe CoreDecl)
tryDemandDecl ctx = knotTryDemandDecl (ctxKnot ctx) ctx
