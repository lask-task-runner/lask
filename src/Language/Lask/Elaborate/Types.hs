{-# LANGUAGE OverloadedStrings #-}

-- | Types from surface syntax (spec 4): a written type as a 'Type',
-- with references to type aliases expanded and the type parameters a
-- declaration binds read with their bounds (4.2).
module Language.Lask.Elaborate.Types
  ( typeVarsOf,
    sTypeNames,
    typeFromS,
    aliasType,
    aliasBody,
    tryAliasBody,
    contractOf,
    contractIn,
    aliasContract,
    namedContract,
    quietly,
    predicateText,
    checked,
    withLocalContracts,
    Subst,
    unifyE,
    unifyOrFail,
    renderSig,
    asWritten,
    paramHeaderTypes,
    headerStaticParams,
    typeToS,
  )
where

import Control.Monad (foldM, forM, unless, when)
import Control.Monad.State.Strict (gets, modify)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import Data.List (nub)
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
import Language.Lask.ErrorCode
import Language.Lask.Lexer.Token (Spanned (..))
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Module.Resolve (GlobalScope (..), TypeTarget (..))
import Language.Lask.Span (Span (..), spanText)
import Language.Lask.Syntax.AST
import Language.Lask.Types

-- | The type parameters a declaration binds (spec 4.2). A name that
-- is also a type alias visible here is a duplicate definition: a type
-- name means one thing throughout a declaration.
--
-- Each comes with its bound, where it has one (spec 4.2): a named
-- bound is one of a closed set, and a type bound is a type that
-- mentions no type parameter.
typeVarsOf :: Ctx -> FilePath -> [TypeParam] -> TC [(Text, Maybe Bound)]
typeVarsOf ctx path tps = do
  mapM_ distinct tps
  mapM param tps
  where
    names = typeParamNames tps
    distinct (TypeParam (Spanned vsp v) _)
      | Just _ <- Map.lookup path (ctxScopes ctx) >>= Map.lookup v . gsTypes =
          abort . diag ENameDuplicate vsp $
            "type parameter '" <> v <> "' has the name of a type alias in scope"
      -- The grammar reads these as its own types, so a parameter of
      -- that name would never be referred to (spec 4.2).
      | v `elem` builtinTypeNames =
          abort . diag ENameDuplicate vsp $
            "type parameter '" <> v <> "' has the name of a built-in type"
      | length [() | w <- names, w == v] > 1 =
          abort (diag ENameDuplicate vsp ("duplicate type parameter: '" <> v <> "'"))
      | otherwise = pure ()
    param (TypeParam (Spanned _ v) mb) = (,) v <$> traverse bound mb
    bound (SBoundNamed (Spanned bsp n)) = case namedBoundFromText n of
      Just b -> pure (BoundNamed b)
      Nothing -> case classNamed ctx path Nothing n of
        Just key -> pure (BoundClass (classRefOf ctx key))
        Nothing ->
          abort . diag ENameUndefined bsp $
            "unknown bound '" <> n <> "': a named bound is comparable, orderable or stringifiable, or a class in scope"
    bound (SBoundQualified (Spanned _ q) (Spanned bsp n)) = case classNamed ctx path (Just q) n of
      Just key -> pure (BoundClass (classRefOf ctx key))
      Nothing -> abort (diag ENameUndefined bsp ("'" <> q <> "." <> n <> "' is not a class"))
    bound (SBoundClass p n) = pure (BoundClass (classRefOf ctx (p, n)))
    bound (SBoundAll sbs) = do
      bs <- mapM part sbs
      redundantParts (zip (map partSpan sbs) bs)
      pure $ case nub (concatMap boundParts bs) of
        [b] -> b
        bs' -> BoundAll bs'
    bound (SBoundType st) = do
      case filter (`elem` names) (sTypeNames st) of
        (v : _) ->
          () <$ abort (diag ETypeIllformed (stypeSpan st) ("a bound cannot mention the type parameter '" <> v <> "'"))
        [] -> pure ()
      t <- typeFromS (withTypeVars [] ctx) path st
      when (t == TyVoid || not (wellFormed t)) $
        () <$ abort (diag ETypeIllformed (stypeSpan st) ("'" <> renderType t <> "' cannot be a bound"))
      pure (BoundType t)
    -- A part of @a + b@ that says nothing the others do not: written
    -- twice, or entailed by another part (spec 4.4). Not an error, as
    -- the bound means the same without it (14.2).
    redundantParts parts =
      sequence_
        [ advise WBoundRedundant psp msg
        | (i, (psp, b)) <- zip [0 :: Int ..] parts,
          let ents = [q | (j, (_, q)) <- zip [0 :: Int ..] parts, j /= i, q /= b, entailsBound q b],
          msg <- take 1 $
            ["'" <> renderBound b <> "' is written twice in this bound" | any ((== b) . snd) (take i parts)]
              <> ["'" <> renderBound b <> "' adds nothing to this bound: '" <> renderBound q <> "' entails it" | q <- ents]
        ]
    partSpan sb = case sb of
      SBoundNamed (Spanned bsp _) -> bsp
      SBoundQualified (Spanned qsp _) (Spanned bsp _) -> qsp <> bsp
      SBoundType st -> stypeSpan st
      _ -> NoSpan
    -- A part of @a + b@ is a named bound or a class (spec 4.2).
    part sb = case sb of
      SBoundType st -> abort (diag ETypeIllformed (stypeSpan st) "a type bound stands alone: only named bounds and classes are joined with +")
      _ -> bound sb

-- | The unqualified type names a type mentions.
sTypeNames :: SType -> [Text]
sTypeNames (SType _ f) = case f of
  SArray t -> sTypeNames t
  SMap k t -> sTypeNames k <> sTypeNames t
  SRecord fs -> concat [sTypeNames t | (_, _, t) <- fs]
  SAsyncHandle t -> sTypeNames t
  SFunction ps r -> concatMap sTypeNames (ps <> [r])
  SNamed Nothing n as -> n : concatMap sTypeNames as
  SNamed (Just _) _ as -> concatMap sTypeNames as
  SUnion ts -> concatMap sTypeNames ts
  SRefined _ t _ -> sTypeNames t
  _ -> []

typeFromS :: Ctx -> FilePath -> SType -> TC Type
typeFromS ctx path st = do
  t <- go st
  unless (wellFormed t) $
    abort (diag ETypeIllformed (stypeSpan st) ("ill-formed type: " <> renderType t))
  pure t
  where
    go (SType sp f) = case f of
      SAny -> pure TyAny
      SNumber -> pure TyNumber
      SString -> pure TyString
      SBool -> pure TyBool
      SNull -> pure TyNull
      SVoid -> pure TyVoid
      SEnvironment -> pure TyEnvironment
      SRunnable -> pure TyRunnable
      SArray t -> TyArray <$> go t
      -- A key type is keyable (spec 4.4): String, Number, or a type
      -- parameter bounded by keyable.
      SMap k t -> do
        kt <- go k
        unless (holds ctx BKeyable kt || any isInferVar (typeVars kt)) $
          abort . diag ETypeBound (stypeSpan k) $
            "a map's key type must be keyable, but here it is "
              <> renderType kt
              <> keyHint kt
        TyMap kt <$> go t
      SAsyncHandle t -> TyAsync <$> go t
      SFunction ps r -> TyFun <$> mapM go ps <*> go r
      SRecord fields -> do
        tys <- foldM addField Map.empty fields
        pure (TyRecord tys)
        where
          addField acc (Spanned fsp k, opt, t) = do
            when (Map.member k acc) $
              abort (diag ETypeFieldDuplicate fsp ("duplicate field: '" <> k <> "'"))
            t' <- go t
            pure (Map.insert k (Field opt t') acc)
      -- An upper_id that is a type parameter of the enclosing
      -- declaration is that parameter; anything else is an alias
      -- reference (spec 4.2, 4.4).
      SNamed Nothing n []
        | n `Set.member` ctxTypeVars ctx -> pure (TyVar n)
        -- The type of a parameter of an enclosing function still
        -- being inferred (spec 4.3), written in by 'inferParams'.
        | isInferVar n -> pure (TyVar n)
      SNamed Nothing n args@(_ : _)
        | n `Set.member` ctxTypeVars ctx ->
            abort . diag ETypeArity sp $
              "type parameter '"
                <> n
                <> "' takes no type arguments, but "
                <> tshowInt (length args)
                <> " were given"
      SNamed q n args -> do
        argTys <- mapM go args
        aliasType ctx path sp q n argTys
      SUnion (u : us) -> mkUnion <$> go u <*> mapM go us
      SUnion [] -> pure TyAny -- unreachable: the parser builds at least two
      -- A refinement is the type it refines (spec 4.7); its predicate
      -- is the contract 'contractOf' reads.
      SRefined _ t _ -> go t

-- | What a key type that is not keyable can be instead (spec 4.4).
keyHint :: Type -> Text
keyHint t = case t of
  TyVar v ->
    " (a type parameter used as a key is declared as <" <> varDisplay v <> ": keyable>)"
  _ -> " (keys are String or Number; for other keys, use Array<Record<key: K, value: V>>)"

aliasType :: Ctx -> FilePath -> Span -> Maybe Text -> Text -> [Type] -> TC Type
aliasType ctx path sp qualifier n args = do
  -- A qualified reference (ns.TypeName) is resolved by first following
  -- the namespace import to its target module, then searching that
  -- module's own type-alias table instead of the current module's
  -- (mirrors 'elabDot's namespace member resolution). Resolve.checkType
  -- (spec 7 phase 3) has already rejected any reference to a non-public
  -- type alias by the time this runs, so no visibility check is needed
  -- here.
  searchPath <- case qualifier of
    Nothing -> pure path
    Just ns ->
      case Map.lookup path (ctxScopes ctx) >>= Map.lookup ns . gsNamespaces of
        Just key -> pure key
        Nothing ->
          abort . suggesting ns (maybe [] (Map.keys . gsNamespaces) (Map.lookup path (ctxScopes ctx))) $
            diag ENameUndefined sp ("undefined namespace: '" <> ns <> "'")
  case Map.lookup searchPath (ctxScopes ctx) >>= Map.lookup n . gsTypes of
    Just (TBuiltinAlias "Error") -> noArgs >> pure errorType
    Just (TBuiltinAlias "CommandResult") -> noArgs >> pure commandResultType
    Just (TBuiltinAlias "CommandOption") -> noArgs >> pure commandOptionType
    Just (TBuiltinAlias "CommandSpec") -> noArgs >> pure commandSpecType
    Just (TBuiltinAlias "CommandSchema") -> noArgs >> pure commandSchemaType
    Just (TBuiltinAlias other) ->
      abort (diag ENameUndefined sp ("internal: unknown builtin alias " <> other))
    -- A parameterised alias is elaborated once with its parameters
    -- standing for themselves, and each reference substitutes its type
    -- arguments into that body (spec 4.2).
    -- An access declaration shares the namespace of type aliases, and
    -- is no type (spec 5).
    Just (TAlias defPath defName)
      | declaresAccess defPath defName ->
          abort (diag ENameUndefined sp ("'" <> n <> "' is an access constraint, not a type; it is written after within"))
    Just (TAlias defPath defName) -> do
      (params, body) <- aliasBody ctx (defPath, defName)
      unless (length args == length params) $
        abort . diag ETypeArity sp $
          "'"
            <> n
            <> "' takes "
            <> tshowInt (length params)
            <> " type arguments, but "
            <> tshowInt (length args)
            <> " were given"
      -- A bounded parameter takes only arguments within its bound
      -- (spec 4.2), checked here, where the alias is applied.
      sequence_
        [ abort (boundViolation ctx sp n v b t)
        | ((v, Just b), t) <- zip params args,
          not (boundHolds ctx path b t)
        ]
      pure (applySubst (Map.fromList (zip (map fst params) args)) body)
    Nothing ->
      abort . suggesting n ([t | isNothing qualifier, t <- builtinTypeNames] <> maybe [] (Map.keys . gsTypes) (Map.lookup searchPath (ctxScopes ctx))) $
        diag ENameUndefined sp ("undefined type: '" <> n <> "'")
  where
    noArgs =
      unless (null args) $
        abort (diag ETypeArity sp ("'" <> n <> "' takes no type arguments"))
    declaresAccess defPath defName = case Map.lookup defPath (progModules (ctxProg ctx)) of
      Just lm -> not (null [() | Decl _ (DAccess a _) <- moduleDecls (lmModule lm), a == defName])
      Nothing -> False

-- | The body of a declared type alias, with the type parameters it
-- binds, elaborated once and cached. A parameterised alias is
-- elaborated with its parameters standing for themselves. An alias
-- that failed fails the types that refer to it, without reporting
-- anything more.
aliasBody :: Ctx -> Key -> TC ([(Text, Maybe Bound)], Type)
aliasBody ctx key = tryAliasBody ctx key >>= maybe dependencyFailed pure

-- | 'aliasBody', recording the alias's error if it fails. Nothing when
-- it failed, now or before.
tryAliasBody :: Ctx -> Key -> TC (Maybe ([(Text, Maybe Bound)], Type))
tryAliasBody ctx key@(defPath, defName) = do
  cached <- gets stAliases
  failed <- gets (fsAliases . stFailures)
  case Map.lookup key cached of
    Just pb -> pure (Just pb)
    Nothing
      | key `Set.member` failed -> pure Nothing
      | otherwise -> do
          (tps, rhs) <- aliasRhs
          r <- recoverTC $ do
            vs <- typeVarsOf ctx defPath tps
            let ctx' = withTypeVars vs ctx
            t <- typeFromS ctx' defPath rhs
            -- Its predicates are checked once, where it is declared,
            -- whether or not a type refers to it (spec 4.7).
            k <- loud (contractIn ctx' defPath Map.empty (Map.fromList [(v, (TyVar v, Nothing)) | (v, _) <- vs]) rhs)
            pure ((vs, t), namedContract defName <$> k)
          case r of
            Right (pb, k) -> do
              modify (\s -> s {stAliases = Map.insert key pb (stAliases s), stAliasContracts = Map.insert key k (stAliasContracts s)})
              pure (Just pb)
            Left f -> do
              recordFailure f
              modifyFailures (\fs -> fs {fsAliases = Set.insert key (fsAliases fs)})
              pure Nothing
  where
    aliasRhs =
      case Map.lookup defPath (progModules (ctxProg ctx)) of
        Just lm
          | (r : _) <- [(tps, t) | Decl _ (DTypeAlias a tps t) <- moduleDecls (lmModule lm), a == defName] ->
              pure r
        _ -> missingDecl ctx ("type alias " <> defName)

paramHeaderTypes :: Ctx -> FilePath -> [Param] -> TC [Type]
paramHeaderTypes ctx path ps =
  sequence
    [ t
    | Param _ f <- ps,
      Just t <- [positionalOf f]
    ]
  where
    positionalOf (PPositional _ _ ann) = Just (maybe (pure TyAny) (typeFromS ctx path) ann)
    positionalOf (PVariadic _ ann) =
      Just (maybe (pure (TyArray TyAny)) (typeFromS ctx path) ann)
    positionalOf (PKeyword {}) = Nothing

-- | The declaration parameter information the annotations give, for a
-- parameter list whose types are written: one that is not is Any.
headerStaticParams :: Ctx -> FilePath -> [Param] -> TC StaticParams
headerStaticParams c path ps = do
  pos <- sequence [(,) n <$> maybe (pure TyAny) (typeFromS c path) ann | Param _ (PPositional n _ ann) <- ps]
  var <- sequence [(,) n <$> variadicElem ann | Param _ (PVariadic n ann) <- ps]
  kws <- sequence [(,) n <$> maybe (pure TyAny) (typeFromS c path) ann | Param _ (PKeyword n _ ann _) <- ps]
  pure (StaticParams pos (listToMaybe var) kws [n | Param _ (PKeyword n _ _ Nothing) <- ps])
  where
    variadicElem ann = do
      t <- maybe (pure (TyArray TyAny)) (typeFromS c path) ann
      case t of
        TyArray e -> pure e
        _ -> dependencyFailed

-- | Encode a semantic type back into surface syntax for adoption.
typeToS :: Span -> Type -> SType
typeToS sp t = SType sp $ case t of
  TyAny -> SAny
  TyNumber -> SNumber
  TyString -> SString
  TyBool -> SBool
  TyNull -> SNull
  TyVoid -> SVoid
  TyEnvironment -> SEnvironment
  TyRunnable -> SRunnable
  TyArray e -> SArray (typeToS sp e)
  TyMap k e -> SMap (typeToS sp k) (typeToS sp e)
  TyRecord fs -> SRecord [(Spanned sp k, fieldOptional f, typeToS sp (fieldType f)) | (k, f) <- Map.toList fs]
  TyAsync e -> SAsyncHandle (typeToS sp e)
  TyFun psL r -> SFunction (map (typeToS sp) psL) (typeToS sp r)
  TyUnion ts -> SUnion (map (typeToS sp) ts)
  TyVar v -> SNamed Nothing v []

-- Refinement types (spec 4.7) ----------------------------------------------------

-- | The contract of the outermost type of an annotation: the predicate
-- written on it, if any, and the predicates its parts take from the
-- refined aliases they name. @scope@ is what a predicate written here
-- reads besides @it@: the parameters declared before it.
contractOf :: Ctx -> FilePath -> Locals -> SType -> TC (Maybe Contract)
contractOf ctx path scope = contractIn ctx path scope Map.empty

-- | 'contractOf' of the body of an alias, where each of its parameters
-- stands for the type its reference gives it, with that type's
-- contract.
contractIn :: Ctx -> FilePath -> Locals -> Map Text (Type, Maybe Contract) -> SType -> TC (Maybe Contract)
contractIn ctx path scope params = go
  where
    go (SType _ f) = case f of
      SRefined r t e -> do
        inner <- go t
        base <- typeOfS t
        c <- elabPredicate ctx path scope base e
        pure (Just (KWhere r (predicateText ctx path e) c inner Nothing))
      SArray t -> fmap KArray <$> go t
      -- A key is checked by what it is, not by a predicate (spec 4.7):
      -- one written on a key type would be checked nowhere.
      SMap k t -> do
        kc <- go k
        when (isJust kc) $
          abort (diag ETypeIllformed (stypeSpan k) "a map's key type cannot be refined: check the keys where the map is built")
        fmap KMap <$> go t
      SRecord fs -> do
        ks <- sequence [fmap ((,) k) <$> go t | (Spanned _ k, _, t) <- fs]
        pure $ case catMaybes ks of
          [] -> Nothing
          kts -> Just (KRecord kts)
      SUnion ts -> do
        ms <- forM ts $ \t -> do
          k <- go t
          case k of
            -- A union is never a member of a union (4.2).
            Just (KUnion inner) -> pure inner
            _ -> (\ty -> [(m, k) | m <- unionMembers ty]) <$> typeOfS t
        let members = concat ms
        pure (if all (isNothing . snd) members then Nothing else Just (KUnion members))
      SNamed Nothing n []
        | Just (_, k) <- Map.lookup n params -> pure k
        | n `Set.member` ctxTypeVars ctx || isInferVar n -> pure Nothing
      SNamed q n args -> do
        tys <- mapM typeOfS args
        ks <- mapM go args
        aliasContract ctx path q n (zip tys ks)
      -- What a function or an async computation gives is not checked by
      -- the type that names it (spec 4.7): a function checks its own.
      _ -> pure Nothing
    typeOfS t = applySubst (Map.map fst params) <$> typeFromS ctx path t

-- | The contract of a reference to a type alias, given its arguments'
-- types and contracts. The alias the reference names has been checked
-- already, by 'typeFromS'.
aliasContract :: Ctx -> FilePath -> Maybe Text -> Text -> [(Type, Maybe Contract)] -> TC (Maybe Contract)
aliasContract ctx path qualifier n args =
  case target of
    Just (TAlias defPath defName) | Just (tps, rhs) <- aliasDecl defPath defName -> do
      let key = (defPath, defName)
          names = typeParamNames tps
      _ <- aliasBody ctx key
      cached <- gets (Map.lookup key . stAliasContracts)
      if all (isNothing . snd) args
        then pure (substContract (Map.fromList (zip names (map fst args))) <$> fromMaybe Nothing cached)
        else -- An argument with a contract of its own puts it where
        -- the parameter stands. The predicates were checked, and
        -- recorded for tooling, where the alias is declared.
          fmap (namedContract defName) <$> quietly (contractIn (withTypeVars [(v, Nothing) | v <- names] ctx) defPath Map.empty (Map.fromList (zip names args)) rhs)
    _ -> pure Nothing
  where
    searchPath = case qualifier of
      Nothing -> Just path
      Just ns -> Map.lookup path (ctxScopes ctx) >>= Map.lookup ns . gsNamespaces
    target = searchPath >>= \p -> Map.lookup p (ctxScopes ctx) >>= Map.lookup n . gsTypes
    aliasDecl defPath defName = do
      lm <- Map.lookup defPath (progModules (ctxProg ctx))
      listToMaybe [(tps, t) | Decl _ (DTypeAlias a tps t) <- moduleDecls (lmModule lm), a == defName]

-- | The contract of an alias's body, its own predicate named by the
-- alias, so that a failure says which type the value is not. A
-- predicate that came from another alias keeps that alias's name.
namedContract :: Text -> Contract -> Contract
namedContract n k = case k of
  KWhere r p c inner Nothing -> KWhere r p c inner (Just n)
  _ -> k

-- | Elaborate @act@ recording nothing for tooling ('stQuiet').
quietly :: TC a -> TC a
quietly act = do
  q <- gets stQuiet
  modify (\s -> s {stQuiet = True})
  r <- act
  modify (\s -> s {stQuiet = q})
  pure r

-- | A predicate as written, on one line, for messages, help and hover.
predicateText :: Ctx -> FilePath -> Expr -> Text
predicateText ctx path e = case Map.lookup path (progModules (ctxProg ctx)) of
  Just lm
    | ws@(_ : _) <- T.words (spanText (lmSource lm) (exprSpan e)) -> T.unwords ws
  _ -> renderPredicate e

-- | A value checked against a contract, if there is one (spec 4.7).
checked :: Maybe Contract -> Text -> Core -> Core
checked Nothing _ c = c
checked (Just k) what c = Core (coreSpan c) (CCheck c k what)

-- | Elaborate with the locals' contracts as @f@ makes them, and
-- restore them after: what a binding hides is visible again after its
-- scope.
withLocalContracts :: (Map Text Contract -> Map Text Contract) -> TC a -> TC a
withLocalContracts f act = do
  saved <- gets stLocalContracts
  modify (\s -> s {stLocalContracts = f saved})
  r <- act
  modify (\s -> s {stLocalContracts = saved})
  pure r

-- Type variable substitution / matching -------------------------------------------------------

type Subst = Map Text Type

-- | First-order matching of a scheme pattern against a concrete type.
unifyE :: Type -> Type -> Subst -> Either Text Subst
unifyE pat actual s = case (pat, actual) of
  (TyVar v, t) -> case Map.lookup v s of
    Just bound
      | bound == t -> Right s
      | otherwise ->
          Left ("type variable " <> v <> " bound to both " <> renderType bound <> " and " <> renderType t)
    Nothing -> Right (Map.insert v t s)
  (TyArray a, TyArray b) -> unifyE a b s
  (TyMap ka a, TyMap kb b) -> unifyE ka kb s >>= unifyE a b
  (TyAsync a, TyAsync b) -> unifyE a b s
  -- Instantiating a union return type against an expected union (spec
  -- 4.4): drop the members the two share, and bind if that leaves one
  -- variable facing one type.
  (TyUnion ps, TyUnion as) ->
    let common = filter (`elem` as) ps
        ps' = filter (`notElem` common) ps
        as' = filter (`notElem` common) as
     in case (ps', as') of
          ([], []) -> Right s
          ([p], [a]) -> unifyE p a s
          _ -> Left (renderType pat <> " does not match " <> renderType actual)
  (TyRecord as, TyRecord bs)
    | Map.keysSet as == Map.keysSet bs,
      map fieldOptional (Map.elems as) == map fieldOptional (Map.elems bs) ->
        foldM
          (\acc (a, b) -> unifyE (fieldType a) (fieldType b) acc)
          s
          (zip (Map.elems as) (Map.elems bs))
  (TyFun aps ar, TyFun bps br)
    | length aps == length bps -> do
        s' <- foldM (\acc (a, b) -> unifyE a b acc) s (zip aps bps)
        unifyE ar br s'
  (a, b)
    | a == b -> Right s
    | otherwise -> Left (renderType a <> " does not match " <> renderType b)

unifyOrFail :: Span -> Type -> Type -> Subst -> TC Subst
unifyOrFail sp pat actual s = case unifyE pat actual s of
  Right s' -> pure s'
  Left msg ->
    abort $
      withExpectedActual (renderSig (applySubst s pat)) (renderType actual) $
        diag ETypeMismatch sp ("type mismatch: " <> asWritten msg)

-- | A signature's type as the source writes it: the marker that keeps
-- a callee's type variables apart from the caller's (spec 4.4) is an
-- implementation device and never appears in a diagnostic.
renderSig :: Type -> Text
renderSig = asWritten . renderType

asWritten :: Text -> Text
asWritten = T.filter (/= '#')
