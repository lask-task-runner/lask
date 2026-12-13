{-# LANGUAGE OverloadedStrings #-}

-- | Symbol tables and name resolution (spec 7.1-7.3).
--
-- Resolution ranks (spec 7.2): 1 innermost local binding, 2 current
-- module top level, 3 named imports, 4 namespace member, 5 builtins
-- (including the reserved @stdin@). @stdin@ cannot be bound at any
-- rank 1-4 position (@E-NAME-DUPLICATE@); every other builtin can be
-- shadowed, and syntactic sugar refers to builtins directly (7.6).
module Language.Lask.Module.Resolve
  ( GlobalScope (..),
    ValueTarget (..),
    TypeTarget (..),
    Publics (..),
    modulePublics,
    namespaceMember,
    entryPublicValues,
    internalDeclaredIn,
    buildScopes,
    resolveProgram,
    ResolvedModule,
    resolveModules,
    resolveProgramFrom,
    validateProgram,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Builtins.Names
import Language.Lask.Diagnostic (Diagnostic (..), mkDiagnostic, suggesting, withNote)
import Language.Lask.ErrorCode
import Language.Lask.Lexer.Token (Spanned (..))
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Span (Span)
import Language.Lask.Syntax.AST
import Language.Lask.Syntax.Scope (childExprs, paramDefaults)

data ValueTarget
  = -- | Defining module and name.
    VTopLevel FilePath Text
  | VBuiltin Text
  deriving (Show, Eq)

data TypeTarget
  = -- | Defining module and alias name.
    TAlias FilePath Text
  | TBuiltinAlias Text
  deriving (Show, Eq, Ord)

-- | Names visible at the top level of one module.
data GlobalScope = GlobalScope
  { gsValues :: Map Text ValueTarget,
    gsTypes :: Map Text TypeTarget,
    gsNamespaces :: Map Text FilePath
  }
  deriving (Show)

-- | Build per-module scopes, check binding collisions, reference
-- validity and type-alias acyclicity. Returns all diagnostics found.
validateProgram :: Program -> Either [Diagnostic] (Map FilePath GlobalScope)
validateProgram prog = case resolveProgram prog of
  ([], scopes) -> Right scopes
  (ds, _) -> Left ds

-- | 'validateProgram', keeping the scopes when there are diagnostics:
-- elaboration still checks the declarations that hold none (spec
-- 14.3).
resolveProgram :: Program -> ([Diagnostic], Map FilePath GlobalScope)
resolveProgram = resolveProgramFrom Map.empty

-- | One module resolved: its scope, the collisions building it found,
-- and the references of its declarations that do not resolve.
data ResolvedModule = ResolvedModule GlobalScope [Diagnostic] [Diagnostic]

-- | Resolve the given modules alone. They must import no module outside
-- them, so that what they find depends on their sources only: the
-- language server keeps the resolution of a project's dependencies
-- ('resolveProgramFrom').
resolveModules :: Program -> [FilePath] -> Map FilePath ResolvedModule
resolveModules prog paths =
  Map.fromList
    [ (p, resolveModule publics lm)
    | p <- paths,
      Just lm <- [Map.lookup p (progModules prog)]
    ]
  where
    publics = Map.map modulePublics (progModules prog)

-- | 'resolveProgram', with the modules already resolved taken as they
-- are.
resolveProgramFrom :: Map FilePath ResolvedModule -> Program -> ([Diagnostic], Map FilePath GlobalScope)
resolveProgramFrom known prog =
  let publics = Map.map modulePublics (progModules prog)
      resolved =
        [ (lmPath lm, fromMaybe (resolveModule publics lm) (Map.lookup (lmPath lm) known))
        | lm <- Map.elems (progModules prog)
        ]
      scopes = Map.fromList [(p, gs) | (p, ResolvedModule gs _ _) <- resolved]
      buildDiags = concat [ds | (_, ResolvedModule _ ds _) <- resolved]
      refDiags = concat [ds | (_, ResolvedModule _ _ ds) <- resolved]
      cycleDiags = aliasCycleDiags prog scopes
   in (buildDiags <> refDiags <> cycleDiags, scopes)

resolveModule :: Map FilePath Publics -> LoadedModule -> ResolvedModule
resolveModule publics lm =
  let (gs, ds) = buildScope publics lm
   in ResolvedModule gs ds (checkModule publics gs lm)

-- | Per-module scopes with the collision diagnostics discarded, so
-- that editor tooling can still resolve names in a program that does
-- not validate.
buildScopes :: Program -> Map FilePath GlobalScope
buildScopes prog = Map.fromList [(p, gs) | (p, (gs, _)) <- scopedModules prog]

scopedModules :: Program -> [(FilePath, (GlobalScope, [Diagnostic]))]
scopedModules prog =
  [ (lmPath lm, buildScope publics lm)
  | lm <- Map.elems (progModules prog)
  ]
  where
    publics = Map.map modulePublics (progModules prog)

data Publics = Publics
  { pubValues :: Set Text,
    pubTypes :: Set Text,
    -- | Public names that come from a re-export (spec 5), mapped to
    -- the module and name they were re-exported from. A consumer must
    -- bind them to that origin, not to the re-exporting module.
    pubOrigins :: Map Text (FilePath, Text),
    -- | The command words the module exports (spec 5): those its own
    -- command declarations register, less the @internal@ ones, and
    -- those it re-exports. A command word keeps its text through a
    -- re-export, so no origin needs recording here: elaboration takes
    -- each word's declaration from the module it names.
    pubCommands :: Set Text,
    -- | The namespaces the module re-exports (spec 5), by the name it
    -- publishes them under, with the module each names.
    pubNamespaces :: Map Text FilePath
  }

modulePublics :: LoadedModule -> Publics
modulePublics lm =
  Publics
    { pubValues = Set.difference (Set.fromList (concatMap valueNames decls) <> reValues) internal,
      pubTypes = Set.difference (Set.fromList (mapMaybe typeName decls) <> reTypes) internal,
      pubCommands =
        Set.difference
          (Set.fromList [n | DCommand ns _ _ <- decls, Spanned _ n <- ns])
          (moduleInternalCommands (lmModule lm))
          <> Set.fromList [n | DExportCommandsFrom ns _ <- decls, Spanned _ n <- ns],
      pubOrigins =
        Map.fromList
          [ (maybe n id a, (reKey path, n))
          | DExportFrom specs path <- decls,
            ImportSpec _ n a <- specs,
            not (maybe n id a `Set.member` internal)
          ],
      pubNamespaces = Map.fromList [(alias, reKey path) | DExportNamespace alias path <- decls]
    }
  where
    decls = map declF (moduleDecls (lmModule lm))
    -- Declarations marked `internal` are not public symbols (spec 5).
    internal = moduleInternal (lmModule lm)
    -- A re-export publishes the names it binds under their post-rename
    -- form (spec 5).
    reexported = [maybe n id a | DExportFrom specs _ <- decls, ImportSpec _ n a <- specs]
    reKey path = Map.findWithDefault (T.unpack path) path (lmImportKeys lm)
    reValues = Set.fromList (filter (not . startsUpper) reexported)
    reTypes = Set.fromList (filter startsUpper reexported)
    startsUpper t = maybe False (\(c, _) -> c >= 'A' && c <= 'Z') (T.uncons t)
    valueNames (DValue n _ _ _) = [n]
    valueNames (DFunction n _ _ _ _ _) = [n]
    -- A class is imported and exported by its name, as its methods
    -- are by theirs (spec 4.6).
    valueNames (DClass n _ ms) = n : [m | ClassMethod _ (Spanned _ m) _ _ _ _ <- ms]
    valueNames _ = []
    -- An access declaration shares the namespace of type aliases
    -- (spec 5), and is imported and exported as one is.
    typeName (DTypeAlias n _ _) = Just n
    typeName (DAccess n _) = Just n
    typeName _ = Nothing

-- | The declaration a namespace member @m.x@ refers to, where @m@
-- names the module at @key@ (spec 5, 7.2). A name that module
-- re-exports is bound in its scope to the module that declared it, as
-- a named import binds it, so the member resolves through that scope;
-- a name the module declares itself resolves to itself. Visibility is
-- not decided here: 'checkModule' has already rejected a member that
-- is not a public symbol of @m@.
namespaceMember :: Map FilePath GlobalScope -> FilePath -> Text -> (FilePath, Text)
namespaceMember scopes key n = case Map.lookup key scopes >>= Map.lookup n . gsValues of
  Just (VTopLevel k n') -> (k, n')
  _ -> (key, n)

-- | The public values and functions of the entry module, in source
-- order, each with the declaration it names: those it declares, less
-- the @internal@ ones, and those it re-exports, under the name it
-- publishes them by (spec 5). These are what the CLI invokes and lists
-- (11.2, 11.6): a re-exported name is as much a public symbol of the
-- module as one it declares.
--
-- The public values of a namespace the module re-exports are public
-- symbols too, by their qualified name: @python.env@ for @export * as
-- python from "./lib/python.lask"@ (spec 5).
entryPublicValues :: Program -> Map FilePath GlobalScope -> [(Text, (FilePath, Text))]
entryPublicValues prog scopes = publicValuesOf (0 :: Int) "" (progEntry prog)
  where
    publicValuesOf depth prefix key = case Map.lookup key (progModules prog) of
      Just lm | depth < 16 ->
        [ (prefix <> n, namespaceMember scopes key n)
        | Decl _ f <- moduleDecls (lmModule lm),
          n <- case f of
            DValue n' _ _ _ -> [n']
            DFunction n' _ _ _ _ _ -> [n']
            DExportFrom specs _ -> [maybe n' id a | ImportSpec _ n' a <- specs]
            _ -> [],
          not (startsUpper n),
          not (n `Set.member` moduleInternal (lmModule lm))
        ]
          <> concat
            [ publicValuesOf (depth + 1) (prefix <> alias <> ".") (Map.findWithDefault (T.unpack p) p (lmImportKeys lm))
            | Decl _ (DExportNamespace alias p) <- moduleDecls (lmModule lm)
            ]
      _ -> []
    startsUpper t = maybe False (\(c, _) -> c >= 'A' && c <= 'Z') (T.uncons t)

-- | The module that declares a name, qualified by the namespaces the
-- entry module publishes (as 'entryPublicValues' names it), when the
-- declaration there is marked @internal@: what the CLI tells apart
-- from a name no module has (spec 11.2).
internalDeclaredIn :: Program -> Text -> Maybe FilePath
internalDeclaredIn prog qualified = do
  key <- moduleOf (0 :: Int) (progEntry prog) namespaces
  lm <- Map.lookup key (progModules prog)
  if name `Set.member` moduleInternal (lmModule lm) then Just key else Nothing
  where
    segs = T.splitOn "." qualified
    namespaces = init segs
    name = last segs
    moduleOf _ key [] = Just key
    moduleOf depth key (alias : rest)
      | depth >= 16 = Nothing
      | otherwise = do
          lm <- Map.lookup key (progModules prog)
          p <- listToMaybe [p' | Decl _ (DExportNamespace a p') <- moduleDecls (lmModule lm), a == alias]
          moduleOf (depth + 1) (Map.findWithDefault (T.unpack p) p (lmImportKeys lm)) rest

-- Scope construction ---------------------------------------------------------

buildScope :: Map FilePath Publics -> LoadedModule -> (GlobalScope, [Diagnostic])
buildScope publics lm = go base [] (moduleDecls (lmModule lm))
  where
    base =
      GlobalScope
        { gsValues =
            Map.fromList
              [(n, VBuiltin n) | n <- Set.toList builtinValueNames]
              <> Map.singleton "stdin" (VBuiltin "stdin"),
          gsTypes =
            Map.fromList
              [(n, TBuiltinAlias n) | n <- Set.toList builtinTypeAliasNames],
          gsNamespaces = Map.empty
        }

    go gs ds [] = (gs, reverse ds)
    go gs ds (Decl sp f : rest) = case f of
      DValue n _ _ _ -> goValue gs ds rest sp n
      DFunction n _ _ _ _ _ -> goValue gs ds rest sp n
      -- A class binds its name and the names of its methods in the
      -- namespace of values (spec 4.6); an instance binds nothing.
      DClass n _ ms ->
        let named = (sp, n) : [(msp, m) | ClassMethod _ (Spanned msp m) _ _ _ _ <- ms]
         in go gs ds (map (\(s', m) -> Decl s' (DValue m Public Nothing (Expr s' ENull))) named <> rest)
      DInstance {} -> go gs ds rest
      DTypeAlias n _ _ -> goType gs ds rest sp n
      -- An access declaration is bound where a type alias is (spec 5);
      -- which of the two a name is, its declaration says.
      DAccess n _ -> goType gs ds rest sp n
      DImportNamed specs path ->
        let key = resolveKey path
            (gs', newDs) = foldl (addImport key) (gs, []) specs
         in go gs' (newDs <> ds) rest
      -- A re-export binds the names locally exactly as a named import
      -- does; being public as well is handled by 'modulePublics'.
      DExportFrom specs path ->
        let key = resolveKey path
            (gs', newDs) = foldl (addImport key) (gs, []) specs
         in go gs' (newDs <> ds) rest
      -- Command words bind no value name (spec ch. 5): they occupy a
      -- namespace of their own, built in "Language.Lask.Elaborate".
      DCommand {} -> go gs ds rest
      DImportCommands {} -> go gs ds rest
      DExportCommandsFrom {} -> go gs ds rest
      -- A module constraint binds nothing (spec 5).
      DWithin {} -> go gs ds rest
      DImportNamespace alias path -> goNamespace gs ds rest sp alias path
      -- A namespace re-export binds the namespace locally exactly as a
      -- namespace import does; being public as well is 'modulePublics'.
      DExportNamespace alias path -> goNamespace gs ds rest sp alias path
      where
        -- The names the grammar reads as types of its own (spec 4.2)
        -- are no more an alias's than the built-in aliases are: one
        -- declared would never be referred to.
        goType gs' ds' rest' sp' n =
          let dups
                | n `elem` builtinTypeNames =
                    [ mkDiagnostic ENameDuplicate StageStatic sp' $
                        "'" <> n <> "' is the name of a built-in type, which no type alias can take"
                    ]
                | otherwise =
                    [ dupDiag sp' n
                      | userType n (gsTypes gs') || n `Set.member` builtinTypeAliasNames
                    ]
           in go gs' {gsTypes = Map.insert n (TAlias (lmPath lm) n) (gsTypes gs')} (dups <> ds') rest'
        goNamespace gs' ds' rest' sp' alias path =
          let key = resolveKey path
              dups =
                [dupDiag sp' alias | conflictsValue alias gs' || Map.member alias (gsNamespaces gs')]
                  <> [coreDiag sp' alias | isUnbindableName alias]
           in go gs' {gsNamespaces = Map.insert alias key (gsNamespaces gs')} (dups <> ds') rest'
        goValue gs' ds' rest' sp' n =
          let dups =
                [dupDiag sp' n | conflictsValue n gs' || Map.member n (gsNamespaces gs')]
                  <> [coreDiag sp' n | isUnbindableName n]
           in go gs' {gsValues = Map.insert n (VTopLevel (lmPath lm) n) (gsValues gs')} (dups <> ds') rest'

    resolveKey path = Map.findWithDefault (T.unpack path) path (lmImportKeys lm)

    addImport key (gs, ds) (ImportSpec sp name alias) =
      let visible = maybe name id alias
          isType = startsUpper name
          nsTarget = Map.lookup key publics >>= Map.lookup name . pubNamespaces
          existsDiag = case Map.lookup key publics of
            Nothing -> []
            Just pub
              | isType && name `Set.member` pubTypes pub -> []
              | not isType && name `Set.member` pubValues pub -> []
              | not isType && Map.member name (pubNamespaces pub) -> []
              | otherwise ->
                  [ suggesting name (Set.toList (if isType then pubTypes pub else pubValues pub)) $
                      mkDiagnostic ENameUndefined StageStatic sp $
                        "module has no public symbol named '" <> name <> "'"
                  ]
          dups
            | isType =
                [ dupDiag sp visible
                  | userType visible (gsTypes gs) || visible `Set.member` builtinTypeAliasNames
                ]
            | otherwise =
                [dupDiag sp visible | conflictsValue visible gs || Map.member visible (gsNamespaces gs)]
                  <> [coreDiag sp visible | isUnbindableName visible]
          -- Follow re-export chains to the declaring module (spec 5).
          (originKey, originName) = followOrigin (0 :: Int) key name
          gs'
            | isType = gs {gsTypes = Map.insert visible (TAlias originKey originName) (gsTypes gs)}
            -- A namespace the module re-exports is imported as one.
            | Just nsKey <- nsTarget = gs {gsNamespaces = Map.insert visible nsKey (gsNamespaces gs)}
            | otherwise = gs {gsValues = Map.insert visible (VTopLevel originKey originName) (gsValues gs)}
       in (gs', existsDiag <> dups <> ds)

    -- The module graph is acyclic, so the depth guard only bounds
    -- pathological inputs.
    followOrigin depth k n
      | depth > 64 = (k, n)
      | otherwise = case Map.lookup k publics >>= Map.lookup n . pubOrigins of
          Just (k', n') -> followOrigin (depth + 1) k' n'
          Nothing -> (k, n)

    -- A collision exists only against user-introduced names; builtins
    -- (rank 5) are shadowable.
    conflictsValue n gs = case Map.lookup n (gsValues gs) of
      Just (VTopLevel _ _) -> True
      _ -> False
    userType n types = case Map.lookup n types of
      Just (TAlias _ _) -> True
      _ -> False
    startsUpper t = maybe False (\(c, _) -> c >= 'A' && c <= 'Z') (T.uncons t)

dupDiag :: Span -> Text -> Diagnostic
dupDiag sp n =
  mkDiagnostic ENameDuplicate StageStatic sp ("duplicate name: '" <> n <> "'")

coreDiag :: Span -> Text -> Diagnostic
coreDiag sp n =
  mkDiagnostic ENameDuplicate StageStatic sp $
    "'" <> n <> "' is a reserved identifier and cannot be bound"

-- Reference checking ---------------------------------------------------------

type Scope = [Set Text]

inScope :: Text -> Scope -> Bool
inScope n = any (Set.member n)

checkModule :: Map FilePath Publics -> GlobalScope -> LoadedModule -> [Diagnostic]
checkModule publics gs lm = concatMap checkDecl (moduleDecls (lmModule lm))
  where
    -- Every type parameter name the module binds anywhere (spec 4.2).
    -- A parameter is scoped to its own declaration, but resolving that
    -- is the elaborator's job: it checks each declaration against its
    -- own parameters and reports one used outside them. This pass only
    -- needs to know that such a name is not simply undefined.
    typeParams =
      Set.fromList
        [ v
        | Decl _ f <- moduleDecls (lmModule lm),
          v <- case f of
            DFunction _ tps ps _ _ body -> typeParamNames tps <> lambdaParams (paramDefaults ps <> [body])
            DTypeAlias _ tps _ -> typeParamNames tps
            DValue _ _ _ e -> lambdaParams [e]
            DClass _ tp ms -> typeParamNames [tp] <> lambdaParams ([d | ClassMethod _ _ _ _ (Just d) _ <- ms] <> concat [paramDefaults ps | ClassMethod _ _ ps _ _ _ <- ms])
            DInstance tps _ _ _ ds -> typeParamNames tps <> lambdaParams (concat [paramDefaults ps <> [b] | Decl _ (DFunction _ _ ps _ _ b) <- ds] <> [e | Decl _ (DValue _ _ _ e) <- ds])
            _ -> []
        ]
    -- Those of the lambdas written anywhere in these expressions.
    lambdaParams es =
      [ v
      | e <- concatMap universe es,
        ELambda tps _ _ _ <- [exprF e],
        v <- typeParamNames tps
      ]
    universe e = e : concatMap universe (childExprs e)

    -- A type bound names types like any annotation, and a class named
    -- through a namespace is resolved as a member of it; a named bound
    -- is checked by the elaborator, which knows the set (spec 4.2).
    checkBound (TypeParam _ mb) = maybe [] checkSBound mb

    checkSBound b = case b of
      SBoundType t -> checkType t
      SBoundAll bs -> concatMap checkSBound bs
      SBoundQualified q n -> checkQualifiedClass q n
      _ -> []

    -- A class named through a namespace is one of its public symbols
    -- (spec 4.6): an internal class, and its methods, stay in its
    -- module, however they are written.
    checkQualifiedClass (Spanned qsp ns) (Spanned nsp n) = case Map.lookup ns (gsNamespaces gs) of
      Just key -> case Map.lookup key publics of
        Just pub
          | n `Set.member` pubValues pub -> []
        pub ->
          [ suggesting n (maybe [] (Set.toList . pubValues) pub) $
              mkDiagnostic ENameUndefined StageStatic nsp $
                "namespace '" <> ns <> "' has no public class '" <> n <> "'"
          ]
      Nothing ->
        [ suggesting ns (Map.keys (gsNamespaces gs)) $
            mkDiagnostic ENameUndefined StageStatic qsp ("undefined namespace: '" <> ns <> "'")
        ]

    checkDecl (Decl _ f) = case f of
      DValue _ _ t e -> maybe [] checkType t <> checkExpr [] e
      DFunction _ tps ps t w body ->
        concatMap checkBound tps
          <> checkParams [] ps
          <> maybe [] checkType t
          <> maybe [] checkAccessRef w
          <> checkExpr [paramNames ps] body
      DTypeAlias _ tps t -> concatMap checkBound tps <> checkType t
      DClass _ tp ms ->
        checkBound tp
          <> concat
            [ checkParams [] ps <> checkType rt <> maybe [] (checkExpr [paramNames ps]) d
            | ClassMethod _ _ ps rt d _ <- ms
            ]
      DInstance tps q c t ds -> concatMap checkBound tps <> maybe [] (`checkQualifiedClass` c) q <> checkType t <> concatMap checkDecl ds
      -- The environment of a command declaration is checked for
      -- static resolvability in "Language.Lask.Elaborate" (spec ch. 5);
      -- here only its name references are resolved.
      DCommand _ e sch -> checkExpr [] e <> maybe [] (checkExpr []) sch
      DImportCommands ns path -> checkCommandImport ns path
      DExportCommandsFrom ns path -> checkCommandImport ns path
      DImportNamed {} -> []
      DExportFrom {} -> []
      DImportNamespace {} -> []
      DExportNamespace {} -> []
      -- The values of an access constraint are literals, read without
      -- names (spec 10.11); one that is not is reported as such. Its
      -- name, where it is written as one, is resolved here.
      DWithin w -> checkAccessRef w
      DAccess _ w -> checkAccessRef w

    -- The name of an access declaration, resolved as a type name is.
    -- That it names an access declaration and not a type alias is
    -- checked where the constraint is read ("Language.Lask.Core.Access").
    checkAccessRef w = case w of
      AccessSpec {} -> []
      AccessAnd ws -> concatMap checkAccessRef ws
      AccessRef sp Nothing n
        | Map.member n (gsTypes gs) -> []
        | otherwise ->
            [ suggesting n [t | (t, TAlias _ _) <- Map.toList (gsTypes gs)] $
                mkDiagnostic ENameUndefined StageStatic sp ("undefined access constraint: '" <> n <> "'")
            ]
      AccessRef sp (Just ns) n -> case Map.lookup ns (gsNamespaces gs) of
        Just key -> case Map.lookup key publics of
          Just pub
            | n `Set.member` pubTypes pub -> []
          pub ->
            [ suggesting n (maybe [] (Set.toList . pubTypes) pub) $
                mkDiagnostic ENameUndefined StageStatic sp $
                  "namespace '" <> ns <> "' has no public access constraint '" <> n <> "'"
            ]
        Nothing ->
          [ suggesting ns (Map.keys (gsNamespaces gs)) $
              mkDiagnostic ENameUndefined StageStatic sp ("undefined namespace: '" <> ns <> "'")
          ]

    -- A command word can be imported only if the target exports it.
    -- A missing module is reported by the loader, not here.
    checkCommandImport ns path =
      case Map.lookup (Map.findWithDefault (T.unpack path) path (lmImportKeys lm)) publics of
        Nothing -> []
        Just pub ->
          [ suggesting n (Set.toList (pubCommands pub)) $
              mkDiagnostic ENameUndefined StageStatic sp $
                "module exports no command '" <> n <> "'"
          | Spanned sp n <- ns,
            not (n `Set.member` pubCommands pub)
          ]

    paramNames ps = Set.fromList [paramName p | p <- ps]
    paramName (Param _ (PPositional n _ _)) = n
    paramName (Param _ (PVariadic n _)) = n
    paramName (Param _ (PKeyword n _ _ _)) = n

    -- Parameters: duplicate/core-name checks, annotation checks, and
    -- default expressions checked in the scope of preceding params
    -- (spec 8.3).
    checkParams :: Scope -> [Param] -> [Diagnostic]
    checkParams outer = go Set.empty
      where
        go _ [] = []
        go seen (Param sp f : rest) =
          let (n, t, d) = case f of
                PPositional n' _ t' -> (n', t', Nothing)
                PVariadic n' t' -> (n', t', Nothing)
                PKeyword n' _ t' d' -> (n', t', d')
           in [dupDiag sp n | n `Set.member` seen]
                <> [coreDiag sp n | isUnbindableName n]
                <> maybe [] checkType t
                <> maybe [] (checkExpr (seen : outer)) d
                <> go (Set.insert n seen) rest

    checkType :: SType -> [Diagnostic]
    checkType (SType sp f) = case f of
      SNamed Nothing n as
        | Map.member n (gsTypes gs) || n `Set.member` typeParams -> concatMap checkType as
        | otherwise ->
            [ suggesting n (builtinTypeNames <> Map.keys (gsTypes gs) <> Set.toList typeParams) $
                mkDiagnostic ENameUndefined StageStatic sp ("undefined type: '" <> n <> "'")
            ]
      SNamed (Just ns) n as ->
        concatMap checkType as <> case Map.lookup ns (gsNamespaces gs) of
          Just key -> case Map.lookup key publics of
            Just pub
              | n `Set.member` pubTypes pub -> []
            pub ->
              [ suggesting n (maybe [] (Set.toList . pubTypes) pub) $
                  mkDiagnostic ENameUndefined StageStatic sp $
                    "namespace '" <> ns <> "' has no public type alias '" <> n <> "'"
              ]
          Nothing ->
            [ suggesting ns (Map.keys (gsNamespaces gs)) $
                mkDiagnostic ENameUndefined StageStatic sp ("undefined namespace: '" <> ns <> "'")
            ]
      SArray t -> checkType t
      SMap k t -> checkType k <> checkType t
      SAsyncHandle t -> checkType t
      SRecord fs -> concatMap (\(_, _, t) -> checkType t) fs
      SFunction ps r -> concatMap checkType ps <> checkType r
      SUnion ts -> concatMap checkType ts
      _ -> []

    checkExpr :: Scope -> Expr -> [Diagnostic]
    checkExpr sc (Expr sp f) = case f of
      EVar n
        | inScope n sc || Map.member n (gsValues gs) -> []
        | otherwise -> [undefDiag sp n]
      EDot inner fld -> case namespaceOf sc inner of
        Just (m, key) ->
          -- Namespace member reference (rank 4).
          case Map.lookup key publics of
            Just pub
              | spannedValue fld `Set.member` pubValues pub -> []
              | Map.member (spannedValue fld) (pubNamespaces pub) ->
                  [ mkDiagnostic ENameUndefined StageStatic (spannedSpan fld) $
                      "'" <> m <> "." <> spannedValue fld <> "' is a namespace, not a value; name one of its members"
                  ]
            pub ->
              [ suggesting (spannedValue fld) (maybe [] (\p -> Set.toList (pubValues p) <> Map.keys (pubNamespaces p)) pub) $
                  mkDiagnostic ENameUndefined StageStatic (spannedSpan fld) $
                    "namespace '" <> m <> "' has no public symbol '" <> spannedValue fld <> "'"
              ]
        Nothing -> checkExpr sc inner
      EIndex e i -> checkExpr sc e <> checkExpr sc i
      ECall fn as -> checkExpr sc fn <> concatMap (checkArg sc) as
      EArray es -> concatMap (checkExpr sc) es
      EObject kvs -> concatMap (checkExpr sc . snd) kvs
      EString ps -> concatMap (checkPart sc) ps
      ELambda tps ps t body ->
        concatMap checkBound tps
          <> checkParams sc ps
          <> maybe [] checkType t
          <> checkExpr (paramNames ps : sc) body
      EBin _ a b -> checkExpr sc a <> checkExpr sc b
      ENot e -> checkExpr sc e
      ENeg e -> checkExpr sc e
      EDo b -> checkBlock sc b
      EIf c t e -> checkExpr sc c <> checkBlock sc t <> maybe [] (checkBlock sc) e
      ECond c a b -> checkExpr sc c <> checkExpr sc a <> checkExpr sc b
      ECase scrut arms ->
        maybe [] (checkExpr sc) scrut
          <> concat
            [ concatMap (checkExpr sc) (valueHeads hs) <> checkExpr sc body
            | CaseArm _ hs body <- arms
            ]
      EFor (Spanned xsp x) xs body ->
        checkExpr sc xs
          <> [coreDiag xsp x | isUnbindableName x]
          <> checkBlock (Set.singleton x : sc) body
      ETry body mCatch mFin ->
        checkBlock sc body
          <> maybe
            []
            ( \(Spanned esp e, h) ->
                [coreDiag esp e | isUnbindableName e]
                  <> checkBlock (Set.singleton e : sc) h
            )
            mCatch
          <> maybe [] (checkBlock sc) mFin
      EAsync e -> checkExpr sc e
      EAwait e -> checkExpr sc e
      ECommand _ env ps -> maybe [] (checkExpr sc) env <> concatMap (checkPart sc) ps
      EEnv _ as os -> concatMap (checkArg sc) (maybe [] id as <> maybe [] id os)
      _ -> []
      where
        -- Locals, top-level declarations, imported names, builtins,
        -- and namespaces, which a misspelt @ns.member@ also reaches.
        undefDiag s n =
          suggesting n (concatMap Set.toList sc <> Map.keys (gsValues gs) <> Map.keys (gsNamespaces gs)) $
            mkDiagnostic ENameUndefined StageStatic s ("undefined name: '" <> n <> "'" <> rawHint n)
        -- The function that once marked an unescaped hole (spec 6.6).
        rawHint n
          | n == "raw" = "; a hole the shell parses is written #!{e} in a command string"
          | otherwise = ""

    -- The namespace an expression names, if it names one: a namespace
    -- in scope, or a namespace that one publishes (spec 5), with the
    -- name it is written as.
    namespaceOf sc (Expr _ ex) = case ex of
      EVar m
        | not (inScope m sc),
          not (Map.member m (gsValues gs)) ->
            (,) m <$> Map.lookup m (gsNamespaces gs)
      EDot inner fld -> do
        (m, key) <- namespaceOf sc inner
        k <- Map.lookup key publics >>= Map.lookup (spannedValue fld) . pubNamespaces
        pure (m <> "." <> spannedValue fld, k)
      _ -> Nothing

    checkArg sc (Arg _ (APos e)) = checkExpr sc e
    checkArg sc (Arg _ (AKw _ e)) = checkExpr sc e

    checkPart sc (TPInterp e) = checkExpr sc e
    checkPart sc (TPRaw e) = checkExpr sc e
    checkPart _ (TPChunk _ _) = []

    -- Do blocks: bindings become visible only after their statement;
    -- rebinding in the same block is a duplicate (spec 7.3, 6.5).
    checkBlock :: Scope -> Block -> [Diagnostic]
    checkBlock outer (Block _ stmts) = go (Set.empty : outer) (map stmtBinding stmts)
      where
        go _ [] = []
        go sc@(layer : rest0) (Stmt sp f : rest) = case f of
          SBind n _ t e ->
            maybe [] checkType t
              <> map (selfReference n) (checkExpr sc e)
              <> [dupDiag sp n | n `Set.member` layer]
              <> [coreDiag sp n | isUnbindableName n]
              <> go (Set.insert n layer : rest0) rest
          SFunDecl {} -> go sc (stmtBinding (Stmt sp f) : rest)
          SExpr e -> checkExpr sc e <> go sc rest
        go [] _ = [] -- unreachable: block scope always pushed
        -- A binding is not in scope in its own right-hand side, so a
        -- function of a block cannot call itself (spec 6.5).
        selfReference n d
          | diagCode d == ENameUndefined,
            ("undefined name: '" <> n <> "'") `T.isPrefixOf` diagMessage d =
              withNote ("a binding of a block is in scope after its statement, not in its own right-hand side; a function that calls itself is declared at the top level") d
          | otherwise = d

-- Type alias cycle detection (spec 4.2) --------------------------------------

-- | The expressions a case arm's heads hold. Type heads hold none
-- (spec 6.4), so they contribute no names to resolve.
valueHeads :: Maybe CaseHeads -> [Expr]
valueHeads (Just (ValueHeads es)) = es
valueHeads _ = []

aliasCycleDiags :: Program -> Map FilePath GlobalScope -> [Diagnostic]
aliasCycleDiags prog scopes =
  [ mkDiagnostic ETypeIllformed StageStatic sp $
      "type alias '" <> n <> "' is recursive (directly or mutually)"
  | (path, n, sp) <- aliasNodes,
    reachesSelf (path, n)
  ]
  where
    aliasNodes =
      [ (lmPath lm, n, declSpan d)
      | lm <- Map.elems (progModules prog),
        d <- moduleDecls (lmModule lm),
        DTypeAlias n _ _ <- [declF d]
      ]

    edges :: Map (FilePath, Text) [(FilePath, Text)]
    edges =
      Map.fromList
        [ ((lmPath lm, n), targets (lmPath lm) t)
        | lm <- Map.elems (progModules prog),
          d <- moduleDecls (lmModule lm),
          DTypeAlias n _ t <- [declF d]
        ]

    targets path t = [tgt | ref <- namedRefs t, Just tgt <- [resolveType path ref]]

    -- A qualified reference is resolved via the *referencing* module's
    -- namespace binding, then the *target* module's own gsTypes — same
    -- two-step lookup as 'elabDot's namespace member resolution. A
    -- cross-module edge here can never close a cycle back to its origin,
    -- because the module dependency graph is already required to be a
    -- DAG (spec 5), so no extra guard is needed beyond the existing one.
    resolveType path (Nothing, n) = Map.lookup path scopes >>= Map.lookup n . gsTypes >>= aliasOf
    resolveType path (Just ns, n) = do
      gs <- Map.lookup path scopes
      key <- Map.lookup ns (gsNamespaces gs)
      gs' <- Map.lookup key scopes
      Map.lookup n (gsTypes gs') >>= aliasOf

    aliasOf (TAlias p a) = Just (p, a)
    aliasOf _ = Nothing

    namedRefs (SType _ f) = case f of
      SNamed q n as -> (q, n) : concatMap namedRefs as
      SArray t -> namedRefs t
      SMap k t -> namedRefs k <> namedRefs t
      SAsyncHandle t -> namedRefs t
      SRecord fs -> concatMap (\(_, _, t) -> namedRefs t) fs
      SFunction ps r -> concatMap namedRefs ps <> namedRefs r
      SUnion ts -> concatMap namedRefs ts
      _ -> []

    reachesSelf start = go Set.empty (Map.findWithDefault [] start edges)
      where
        go _ [] = False
        go seen (x : xs)
          | x == start = True
          | x `Set.member` seen = go seen xs
          | otherwise = go (Set.insert x seen) (Map.findWithDefault [] x edges <> xs)
