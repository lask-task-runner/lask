{-# LANGUAGE OverloadedStrings #-}

-- | Core AST: the target of static desugaring (spec 7.6). All sugar
-- (@if@\/@for@\/@try@\/@do@ sequencing of @return@\/commands\/@async@)
-- has been normalized; applications are positional plus statically
-- validated keyword arguments; every callable carries the information
-- needed for runtime binding (8.3) and 'FunctionRef' serialization
-- (13.2).
module Language.Lask.Core.AST
  ( Core (..),
    CoreF (..),
    CorePart (..),
    CoreStmt (..),
    VarRef (..),
    IndexKind (..),
    PrimOp (..),
    Lam (..),
    Contract (..),
    ParamCheck (..),
    substContract,
    contractPredicates,
    contractHeld,
    predicatesHeld,
    onlyHeld,
    renderRefinedType,
    renderAliasedType,
    coreChildren,
    transformCore,
    substCoreTypes,
  )
where

import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Span (Span)
import qualified Data.Map.Strict as Map
import Language.Lask.Types (Field (..), Refinement (..), Type (..), applySubst, refinementKeyword, renderType)

data Core = Core {coreSpan :: Span, coreF :: CoreF}
  deriving (Show, Eq)

data VarRef
  = LocalRef Text
  | -- | Top-level declaration: module key and name.
    TopRef FilePath Text
  | -- | Builtin symbol (including the reserved @stdin@).
    BuiltinRef Text
  | -- | A top-level declaration whose type parameters carry a class
    -- bound (spec 4.6), at the types it is instantiated at here, for
    -- those parameters. Elaboration replaces every one whose types
    -- are concrete with a 'TopRef' to the declaration specialized at
    -- them: it remains only in a declaration that is itself generic,
    -- which nothing runs.
    InstRef FilePath Text [(Text, Type)]
  deriving (Show, Eq)

data CoreF
  = CNull
  | CBool Bool
  | CNumber Scientific
  | CStrLit Text
  | -- | Interpolated string: concatenation of parts.
    CStr [CorePart]
  | CVar VarRef
  | CArray [Core]
  | -- | Object literal typed as @Map\<String, T\>@, the only map an
    -- object literal with keys can be (spec 4.3).
    CMapLit [(Text, Core)]
  | -- | Object literal typed as @Record\<...\>@.
    CRecordLit [(Text, Core)]
  | CLam Lam
  | -- | Application: function, positional args, keyword args
    -- (statically validated; missing keywords are filled from the
    -- callee's defaults at call time, spec 8.3).
    CApp Core [Core] [(Text, Core)]
  | -- | Record field access (statically guaranteed, spec 8.9).
    CDot Core Text
  | -- | Index access; the container kind is statically known.
    CIndex IndexKind Core Core
  | -- | Normalized @choose@: only the selected branch is evaluated.
    CIf Core Core Core
  | CAnd Core Core
  | COr Core Core
  | CNot Core
  | CBin PrimOp Core Core
  | CDo [CoreStmt]
  | -- | Core @await@ application (spec 6.3).
    CAwait Core
  | -- | Environment construction (core expression, spec 8.8): kind
    -- (@local@\/@docker@) and named arguments. The image a @docker@
    -- environment runs is a literal @image@ (a registry reference) or
    -- @dockerfile@ (a recipe), taken from the head it was written with
    -- (spec 6.7).
    CEnv Text [(Text, Core)]
  | -- | A runnable (spec 6.7, 15.5): an environment and the run options
    -- given to it, from @runnable(...)@ or @#head{...}@. It never
    -- changes the image.
    CRunnable Core [(Text, Core)]
  | -- | @cast@ with its statically determined target type (15.8).
    CCast Core Type
  | -- | The condition of a @case@ type head (spec 6.4): true when the
    -- value passes the runtime type check of @cast@ at this type.
    -- Unlike 'CCast' it neither converts the value nor fails.
    CIsType Core Type
  | -- | A value checked against the contract of a refinement type
    -- (spec 4.7), with what the check is of (@the value of 'port'@):
    -- the value when it satisfies the contract, and otherwise the
    -- failure @E-RUNTIME-REFINEMENT@.
    CCheck Core Contract Text
  | -- | Whether a value satisfies a contract (spec 4.7): the second
    -- half of the condition of a @case@ type head that is refined
    -- (6.4).
    CHolds Core Contract
  deriving (Show, Eq)

-- | What the refinement types of a type ask of its values beyond the
-- type (spec 4.7). A part of the type that refines nothing has no
-- contract: a 'Contract' is built only where something is to be
-- checked.
data Contract
  = -- | A predicate: how it is held, proved or assumed; as written,
    -- for messages, help and hover; as core, in which the local @it@
    -- is the value; and the contract of the type it refines, when that
    -- has one, as an alias of another refined alias does; and the
    -- name of the alias it is the predicate of, which a failure names.
    KWhere Refinement Text Core (Maybe Contract) (Maybe Text)
  | -- | Every element.
    KArray Contract
  | -- | Every value of a map.
    KMap Contract
  | -- | The fields named, where they are present.
    KRecord [(Text, Contract)]
  | -- | A union with a refined member: every member, with its
    -- contract if it has one. A value satisfies it when it is of a
    -- member whose contract it satisfies.
    KUnion [(Type, Maybe Contract)]
  deriving (Show, Eq)

-- | A parameter whose type is refined (spec 4.7): its name, whether it
-- is a secret (6.10), whose value a failure does not show, and its
-- contract.
data ParamCheck = ParamCheck
  { pcName :: Text,
    pcSecret :: Bool,
    pcContract :: Contract
  }
  deriving (Show, Eq)

-- | The predicates of a contract, as written.
contractPredicates :: Contract -> [Text]
contractPredicates k = case k of
  KWhere _ p _ inner _ -> maybe [] contractPredicates inner <> [p]
  KArray c -> contractPredicates c
  KMap c -> contractPredicates c
  KRecord fs -> concatMap (contractPredicates . snd) fs
  KUnion ms -> concat [contractPredicates c | (_, Just c) <- ms]

-- | How the predicates of a contract are held (spec 4.7), each way
-- once, proved first.
contractHeld :: Contract -> [Refinement]
contractHeld k = [r | r <- [Proved, Assumed], any ((== r) . fst) (heldPredicates k)]

-- | The predicates of a contract held a way, as written.
predicatesHeld :: Refinement -> Contract -> [Text]
predicatesHeld r k = [p | (r', p) <- heldPredicates k, r' == r]

heldPredicates :: Contract -> [(Refinement, Text)]
heldPredicates k = case k of
  KWhere r p _ inner _ -> maybe [] heldPredicates inner <> [(r, p)]
  KArray c -> heldPredicates c
  KMap c -> heldPredicates c
  KRecord fs -> concatMap (heldPredicates . snd) fs
  KUnion ms -> concat [heldPredicates c | (_, Just c) <- ms]

-- | A contract of only the predicates held a way; Nothing when none
-- is. A member of a union keeps its place, unrefined, so that the
-- values the union holds are the same.
onlyHeld :: Refinement -> Contract -> Maybe Contract
onlyHeld r k = case k of
  KWhere r' p c inner n
    | r' == r -> Just (KWhere r' p c (onlyHeld r =<< inner) n)
    | otherwise -> onlyHeld r =<< inner
  KArray c -> KArray <$> onlyHeld r c
  KMap c -> KMap <$> onlyHeld r c
  KRecord fs -> case [(f, c') | (f, c) <- fs, Just c' <- [onlyHeld r c]] of
    [] -> Nothing
    fs' -> Just (KRecord fs')
  KUnion ms
    | any (\(_, c) -> (onlyHeld r =<< c) /= Nothing) ms -> Just (KUnion [(t, onlyHeld r =<< c) | (t, c) <- ms])
    | otherwise -> Nothing
-- | A type with the predicates its contract holds it to, for help and
-- hover (spec 4.7, 11.6): @Number where it > 0@, or @Number where!!
-- it > 0@ for an assumed one, each predicate as it is written. The
-- predicates of a refined alias of a refined alias are joined when
-- they are held alike, and otherwise follow one another in order,
-- @Number where!! it > 0 where it < 10@. A refined part of a
-- composite type is parenthesized: @Array<(Number where it > 0)>@ is
-- no type the grammar reads, and says what is checked. A type that is
-- a refined alias is shown by its name too, before what it stands for:
-- @Port (Number where it >= 1 && ...)@, @Array<Port (Number where ...)>@.
renderRefinedType :: Type -> Maybe Contract -> Text
renderRefinedType t Nothing = renderType t
renderRefinedType t (Just k) = case (k, t) of
  (KWhere _ _ _ _ (Just n), _) -> n <> " (" <> renderRefinedType t (Just (unnamed k)) <> ")"
  (KWhere {}, _) -> case groups (predicates k) of
    gs -> T.unwords (renderType t : [refinementKeyword r <> " " <> conj ps | (r, ps) <- gs])
  (KArray e, TyArray et) -> "Array<" <> nested et e <> ">"
  (KMap e, TyMap kt et) -> "Map<" <> renderType kt <> ", " <> nested et e <> ">"
  (KRecord fs, TyRecord fts) ->
    "Record<"
      <> T.intercalate
        ", "
        [ n <> (if fieldOptional fld then "?" else "") <> ": " <> maybe (renderType (fieldType fld)) (nested (fieldType fld)) (lookup n fs)
        | (n, fld) <- Map.toList fts
        ]
      <> ">"
  (KUnion ms, _) -> T.intercalate " | " [maybe (renderType m) (nested m) c | (m, c) <- ms]
  _ -> renderType t
  where
    predicates c = case c of
      KWhere r p _ inner _ -> maybe [] predicates inner <> [(r, p)]
      _ -> []
    -- Runs of predicates held alike, in order.
    groups :: [(Refinement, Text)] -> [(Refinement, [Text])]
    groups = foldr add []
      where
        add (r, p) ((r', ps) : rest) | r == r' = (r, p : ps) : rest
        add (r, p) rest = (r, [p]) : rest
    conj [p] = p
    conj ps = T.intercalate " && " ["(" <> p <> ")" | p <- ps]
    nested et e = case e of
      KWhere _ _ _ _ Nothing -> "(" <> renderRefinedType et (Just e) <> ")"
      _ -> renderRefinedType et (Just e)
    unnamed c = case c of
      KWhere r p core inner _ -> KWhere r p core inner Nothing
      _ -> c

-- | A type as a usage line shows it (spec 11.6): each part that is a
-- refined alias by the alias's name, @--port <Port>@,
-- @--ports <Array<Port>>@, and any other part as its type, without
-- predicates.
renderAliasedType :: Type -> Maybe Contract -> Text
renderAliasedType t Nothing = renderType t
renderAliasedType t (Just k) = case (k, t) of
  (KWhere _ _ _ _ (Just n), _) -> n
  (KArray e, TyArray et) -> "Array<" <> renderAliasedType et (Just e) <> ">"
  (KMap e, TyMap kt et) -> "Map<" <> renderType kt <> ", " <> renderAliasedType et (Just e) <> ">"
  (KRecord fs, TyRecord fts) ->
    "Record<"
      <> T.intercalate
        ", "
        [ n <> (if fieldOptional fld then "?" else "") <> ": " <> renderAliasedType (fieldType fld) (lookup n fs)
        | (n, fld) <- Map.toList fts
        ]
      <> ">"
  (KUnion ms, _) -> T.intercalate " | " [renderAliasedType m c | (m, c) <- ms]
  _ -> renderType t

data CorePart = CPText Text | CPExpr Core
  deriving (Show, Eq)

data CoreStmt = CSBind Text Core | CSExpr Core
  deriving (Show, Eq)

data IndexKind = IdxArray | IdxMap | IdxRecord
  deriving (Show, Eq)

data PrimOp
  = PAdd
  | PSub
  | PMul
  | PDiv
  | PEq
  | PNe
  | PLt
  | PLe
  | PGt
  | PGe
  deriving (Show, Eq)

data Lam = Lam
  { -- | Declaration name, or @\<lambda\@line:col\>@ for anonymous
    -- lambdas (13.2).
    lamName :: Text,
    lamModule :: FilePath,
    lamPositional :: [Text],
    lamVariadic :: Maybe Text,
    -- | Keyword parameters with their default expressions, evaluated
    -- at call time when unbound (8.3). A required keyword parameter
    -- has none: every call binds it (7.5).
    lamKeywords :: [(Text, Maybe Core)],
    lamBody :: Core,
    -- | The function type ('Language.Lask.Types.TyFun').
    lamType :: Type,
    -- | The parameters whose types are refined (spec 4.7), in the
    -- order they are declared, with their contracts: checked once
    -- every parameter is bound, before the body (8.3).
    lamChecks :: [ParamCheck],
    -- | The name a block binds a lambda to, as a function declared in
    -- it (6.5) is: what the messages of its refinements (4.7) call it,
    -- which its generated 'lamName' does not.
    lamCalled :: Maybe Text
  }
  deriving (Show, Eq)

-- | The immediate sub-expressions of a core node, keyword defaults of
-- a lambda included: they are evaluated on behalf of a call, so a walk
-- that asks what an expression can reach has to see them.
coreChildren :: Core -> [Core]
coreChildren c = case coreF c of
  CStr ps -> [e | CPExpr e <- ps]
  CArray es -> es
  CMapLit kvs -> map snd kvs
  CRecordLit kvs -> map snd kvs
  CLam lam -> [d | (_, Just d) <- lamKeywords lam] <> [lamBody lam]
  CApp fn pos kw -> fn : pos <> map snd kw
  CDot e _ -> [e]
  CIndex _ a b -> [a, b]
  CIf a b c' -> [a, b, c']
  CAnd a b -> [a, b]
  COr a b -> [a, b]
  CNot a -> [a]
  CBin _ a b -> [a, b]
  CDo stmts -> concatMap stmtExpr stmts
  CAwait a -> [a]
  CEnv _ args -> map snd args
  CRunnable e args -> e : map snd args
  CCast a _ -> [a]
  CIsType a _ -> [a]
  -- A contract's predicates compute and read only the value and the
  -- parameters (spec 4.7): nothing a walk over what an expression
  -- reaches has to see.
  CCheck a _ _ -> [a]
  CHolds a _ -> [a]
  CNull -> []
  CBool _ -> []
  CNumber _ -> []
  CStrLit _ -> []
  CVar _ -> []
  where
    stmtExpr (CSBind _ e) = [e]
    stmtExpr (CSExpr e) = [e]

-- | Rebuild a core expression bottom up, applying the function to
-- every node after its children.
transformCore :: (Core -> Core) -> Core -> Core
transformCore f = go
  where
    go (Core sp c) = f (Core sp (step c))
    step c = case c of
      CStr ps -> CStr [case p of CPExpr e -> CPExpr (go e); t -> t | p <- ps]
      CArray es -> CArray (map go es)
      CMapLit kvs -> CMapLit [(k, go v) | (k, v) <- kvs]
      CRecordLit kvs -> CRecordLit [(k, go v) | (k, v) <- kvs]
      CLam lam -> CLam lam {lamKeywords = [(k, fmap go d) | (k, d) <- lamKeywords lam], lamBody = go (lamBody lam)}
      CApp fn pos kw -> CApp (go fn) (map go pos) [(k, go v) | (k, v) <- kw]
      CDot e n -> CDot (go e) n
      CIndex k a b -> CIndex k (go a) (go b)
      CIf a b c' -> CIf (go a) (go b) (go c')
      CAnd a b -> CAnd (go a) (go b)
      COr a b -> COr (go a) (go b)
      CNot a -> CNot (go a)
      CBin o a b -> CBin o (go a) (go b)
      CDo stmts -> CDo [case st of CSBind n e -> CSBind n (go e); CSExpr e -> CSExpr (go e) | st <- stmts]
      CAwait a -> CAwait (go a)
      CEnv k args -> CEnv k [(n, go v) | (n, v) <- args]
      CRunnable e args -> CRunnable (go e) [(n, go v) | (n, v) <- args]
      CCast a t -> CCast (go a) t
      CIsType a t -> CIsType (go a) t
      CCheck a k w -> CCheck (go a) k w
      CHolds a k -> CHolds (go a) k
      other -> other

-- | Put types in for type variables throughout a core expression: in
-- the types its lambdas, casts and type tests carry, and in the
-- instantiations of the generic declarations it refers to.
substCoreTypes :: [(Text, Type)] -> Core -> Core
substCoreTypes [] = id
substCoreTypes pairs = transformCore one
  where
    sub = applySubst (Map.fromList pairs)
    one (Core sp c) = Core sp $ case c of
      CLam lam -> CLam lam {lamType = sub (lamType lam), lamChecks = [pc {pcContract = subK (pcContract pc)} | pc <- lamChecks lam]}
      CCast a t -> CCast a (sub t)
      CIsType a t -> CIsType a (sub t)
      CCheck a k w -> CCheck a (subK k) w
      CHolds a k -> CHolds a (subK k)
      CVar (InstRef p n inst) -> CVar (InstRef p n [(v, sub t) | (v, t) <- inst])
      other -> other
    subK = substContract (Map.fromList pairs)

-- | Put types in for type variables in the member types of a contract.
substContract :: Map.Map Text Type -> Contract -> Contract
substContract m k = case k of
  KWhere r p c inner n -> KWhere r p c (fmap (substContract m) inner) n
  KArray c -> KArray (substContract m c)
  KMap c -> KMap (substContract m c)
  KRecord fs -> KRecord [(f, substContract m c) | (f, c) <- fs]
  KUnion ms -> KUnion [(applySubst m t, fmap (substContract m) c) | (t, c) <- ms]
