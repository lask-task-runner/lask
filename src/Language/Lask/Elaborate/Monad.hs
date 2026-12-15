{-# LANGUAGE OverloadedStrings #-}

-- | The elaboration monad: the context and state elaboration runs in,
-- the results it records for a program, and the helpers that record
-- them and report diagnostics.
module Language.Lask.Elaborate.Monad
  ( Key,
    CoreDecl (..),
    StaticParams (..),
    CoreProgram (..),
    SchemaUse (..),
    CommandUse (..),
    HoverInfo (..),
    Ctx (..),
    classIndex,
    ClassEnv (..),
    emptyClassEnv,
    ClassInfo (..),
    MethodInfo (..),
    InstanceInfo (..),
    settled,
    withTypeVars,
    boundMap,
    addTypeVars,
    generalizedVars,
    monoLambda,
    boundOf,
    conforms,
    holds,
    boundViolation,
    St (..),
    Failures (..),
    modifyFailures,
    CommandEntry (..),
    EnvSource (..),
    Failure (..),
    TC,
    recordCommandUse,
    renderEnvCore,
    recordVar,
    recordBuiltin,
    declContract,
    Locals,
    abort,
    dependencyFailed,
    failWith,
    advise,
    unlessQuiet,
    loud,
    tryTC,
    recoverTC,
    recordFailure,
    missingDecl,
    diag,
    mismatch,
    IVar (..),
    isInferVar,
    tshowInt,
    Knot (..),
  )
where

import Control.Monad (unless)
import Control.Monad.State.Strict (StateT (runStateT), get, gets, lift, modify, put)
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.CommandSchema (Schema)
import Language.Lask.Core.AST
import Language.Lask.Diagnostic
import Language.Lask.ErrorCode
import Language.Lask.Lexer.Token (Spanned (..))
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Module.Resolve (GlobalScope (..))
import Language.Lask.Runtime.Image (recipeSource)
import Language.Lask.Span (Span (..))
import Language.Lask.Syntax.AST
import Language.Lask.Syntax.Shell (SimpleCommand (..))
import Language.Lask.Types

-- Program-level results ------------------------------------------------------

type Key = (FilePath, Text)

data CoreDecl = CoreDecl
  { cdModule :: FilePath,
    cdName :: Text,
    -- | Type parameters the declaration binds (spec 4.2); empty for a
    -- monomorphic declaration, which is every declaration that does
    -- not write @\<...\>@.
    cdTypeVars :: [Text],
    cdType :: Type,
    cdCore :: Core,
    -- | Declaration parameter info (spec 7.5) when the declaration is
    -- a function or a directly lambda-valued binding.
    cdParams :: Maybe StaticParams,
    -- | Bounds of the type parameters that have one (spec 4.2).
    cdBounds :: Map Text Bound
  }
  deriving (Show, Eq)

-- | Static declaration parameter information (spec 7.5): what a call
-- site may use when the callee resolves to a declaration.
data StaticParams = StaticParams
  { spPositional :: [(Text, Type)],
    -- | Variadic parameter with its element type.
    spVariadic :: Maybe (Text, Type),
    spKeywords :: [(Text, Type)],
    -- | The keyword parameters without a default, which every call
    -- has to bind (7.5).
    spRequired :: [Text]
  }
  deriving (Show, Eq)

data CoreProgram = CoreProgram
  { cpEntry :: FilePath,
    cpBaseDir :: FilePath,
    cpDecls :: Map Key CoreDecl,
    -- | The declarations everything the program can evaluate starts
    -- from (spec 10.3, 11.4): every declaration of the entry module,
    -- and every public value it re-exports, by name or through a
    -- namespace, since the CLI calls those as it calls its own
    -- (11.2).
    cpRoots :: [Key],
    -- | Names of the entry module marked @internal@ (spec 5): not
    -- reachable from the CLI or from help listings.
    cpInternal :: Set Text,
    -- | Each module's command words and the environments they name
    -- (spec ch. 5). Kept for enumeration (11.4) and for @lask cmd@
    -- (11.8), which must resolve a command the module declares even
    -- when no task uses it.
    cpCommands :: Map FilePath (Map Text Core),
    -- | Every command execution expression, with the environment it
    -- resolved to and the command words that selected it. Recorded for
    -- editor tooling: the environment dispatch derived is not present
    -- in the text, and the words that carry it must be visible as the
    -- references they are (spec 10.9).
    cpCommandUses :: [CommandUse],
    -- | Name references with their types, recorded during
    -- elaboration for editor tooling (hover).
    cpHover :: [HoverInfo],
    -- | Advisory diagnostics (spec 14.2), in source order.
    cpAdvisories :: [Advisory],
    -- | For each declaration, the command words through which its own
    -- command strings take their environment by dispatch (10.9), with
    -- the module whose table holds them, for the check before a run
    -- (spec ch. 5).
    cpDispatched :: Map Key [(FilePath, Text)],
    -- | Each module's command words that have a schema (spec ch. 5).
    cpSchemas :: Map FilePath (Map Text Schema),
    -- | Every simple command checked against a schema, for editor
    -- tooling.
    cpSchemaUses :: [SchemaUse],
    -- | The types each class has an instance for (spec 4.6), by the
    -- class's module and name: what the CLI instantiates a type
    -- parameter with a class bound at (11.2).
    cpInstances :: Map Key [Type]
  }
  deriving (Show)

-- | One simple command of a dispatched command string, with the
-- schema of its command word (spec ch. 5).
data SchemaUse = SchemaUse
  { suWord :: Text,
    suSchema :: Schema,
    suCommand :: SimpleCommand
  }
  deriving (Show)

-- | One command execution expression as elaboration resolved it.
data CommandUse = CommandUse
  { -- | Span of the whole expression, anchored at its @$@.
    cuSpan :: Span,
    -- | The environment dispatch derived, in the notation of
    -- environment expressions. Nothing when the expression carries an
    -- environment specification of its own: that is already written at
    -- the site, and nothing needs to stand in for it.
    cuEnv :: Maybe Text,
    -- | The command words that selected it, empty when the expression
    -- carried an explicit environment specification.
    cuWords :: [Spanned Text],
    -- | The command string as written, for listing the programs it
    -- runs (spec 11.4).
    cuParts :: [TextPart]
  }
  deriving (Show, Eq)

-- | A resolved name occurrence: where it was written, what it is, and
-- (for top-level targets) which declaration it refers to.
data HoverInfo = HoverInfo
  { hiSpan :: Span,
    hiName :: Text,
    hiType :: Type,
    hiDecl :: Maybe Key,
    -- | The builtin it refers to, when it refers to one: builtins
    -- have no declaration to take documentation from.
    hiBuiltin :: Maybe Text,
    -- | What the refinement of its type asks of it (spec 4.7), when
    -- it is refined.
    hiContract :: Maybe Contract
  }
  deriving (Show, Eq)

-- Elaboration monad ----------------------------------------------------------

data Ctx = Ctx
  { ctxProg :: Program,
    ctxScopes :: Map FilePath GlobalScope,
    -- | Type parameters of the declaration being elaborated (spec
    -- 4.2). An @upper_id@ in this set is that parameter; anything else
    -- is a type alias reference.
    ctxTypeVars :: Set Text,
    -- | Bounds of those type parameters that have one (spec 4.2).
    ctxBounds :: Map Text Bound,
    -- | Whether name resolution reported errors (spec 14.3). The
    -- declarations they are in are not elaborated, and a reference to
    -- something they left out follows from them.
    ctxNamesFailed :: Bool,
    -- | Declarations as checked after their parameters' types were
    -- inferred (spec 4.3): the written declaration with those types
    -- written in. A recursive call reads its header from here.
    ctxDeclOverride :: Map Key Decl,
    -- | The program's classes and instances (spec 4.6).
    ctxEnv :: ClassEnv,
    -- | The type parameters in scope that a local function declares
    -- (spec 6.1): never specialized, so they are ordered as Number and
    -- String are, by the language (4.6).
    ctxLocalVars :: Set Text,
    -- | The program's class declarations, and the class each method
    -- belongs to, by module and name: read once, since a name is
    -- looked up here for every reference.
    ctxClassDecls :: Map Key (Span, TypeParam, [ClassMethod]),
    ctxMethodClass :: Map Key Text,
    -- | The entry points of 'Language.Lask.Elaborate' that the
    -- modules it imports call back into.
    ctxKnot :: Knot
  }

-- | Elaboration is one recursion: a type can carry a predicate, which
-- is an expression elaborated as any other (spec 4.7), and a command
-- holds expressions and names declarations (6.6, 6.7), and so does a
-- class's instance (4.6). The modules that
-- 'Language.Lask.Elaborate' imports reach the parts of that recursion
-- it defines through these, which it ties when it makes the context.
data Knot = Knot
  { -- | 'Language.Lask.Elaborate.elabPredicate'.
    knotPredicate :: Ctx -> FilePath -> Locals -> Type -> Expr -> TC Core,
    -- | 'Language.Lask.Elaborate.infer'.
    knotInfer :: Ctx -> FilePath -> Locals -> Expr -> TC (Core, Type),
    -- | 'Language.Lask.Elaborate.check'.
    knotCheck :: Ctx -> FilePath -> Locals -> Expr -> Type -> TC Core,
    -- | 'Language.Lask.Elaborate.elabString'.
    knotString :: Ctx -> FilePath -> Locals -> Span -> [TextPart] -> TC (Core, Type),
    -- | 'Language.Lask.Elaborate.demandDecl'.
    knotDemandDecl :: Ctx -> Key -> TC CoreDecl,
    -- | 'Language.Lask.Elaborate.tryDemandDecl'.
    knotTryDemandDecl :: Ctx -> Key -> TC (Maybe CoreDecl)
  }

-- | The class declarations of a program ('ctxClassDecls') and the class
-- of each method ('ctxMethodClass').
classIndex :: Program -> (Map Key (Span, TypeParam, [ClassMethod]), Map Key Text)
classIndex prog =
  ( Map.fromList decls,
    Map.fromList [((p, m), n) | ((p, n), (_, _, ms)) <- decls, ClassMethod _ (Spanned _ m) _ _ _ _ <- ms]
  )
  where
    decls =
      [ ((lmPath lm, n), (sp, tp, ms))
      | lm <- Map.elems (progModules prog),
        Decl sp (DClass n tp ms) <- moduleDecls (lmModule lm)
      ]

-- | The classes and instances of a program (spec 4.6), read before any
-- declaration is elaborated.
data ClassEnv = ClassEnv
  { clsClasses :: Map Key ClassInfo,
    clsInstances :: [InstanceInfo],
    -- | Each method an instance writes, as the declaration it is
    -- elaborated as: named for the instance, with the types the
    -- class's signature gives it written in where it leaves them out.
    clsSynthetic :: Map Key Decl
  }

emptyClassEnv :: ClassEnv
emptyClassEnv = ClassEnv Map.empty [] Map.empty

data ClassInfo = ClassInfo
  { ciParam :: TypeParam,
    ciMethods :: [(Text, MethodInfo)]
  }

data MethodInfo = MethodInfo
  { miParams :: [Param],
    miDefault :: Maybe Expr,
    -- | The method's type, in terms of the class's type parameter;
    -- Nothing where its signature does not elaborate, which the check
    -- of the class reports.
    miType :: Maybe Type
  }

data InstanceInfo = InstanceInfo
  { iiModule :: FilePath,
    iiSpan :: Span,
    iiClass :: Key,
    -- | The type it is for, which mentions its type parameters when it
    -- is parametric.
    iiHead :: Type,
    iiDecls :: [Decl],
    -- | The type parameters of a parametric instance, with their bounds
    -- as written and as read (spec 4.6).
    iiTypeParams :: [TypeParam],
    iiParams :: [(Text, Maybe Bound)]
  }

-- | A type is settled at this point when every variable it still
-- mentions is a type parameter of the declaration being elaborated
-- (spec 4.4): those stand for themselves and nothing can instantiate
-- them further, so a pattern holding one is as concrete as it gets.
settled :: Ctx -> Type -> Bool
settled ctx t = all (\v -> isInferVar v || v `Set.member` ctxTypeVars ctx) (typeVars t)

-- | Elaborate @act@ with @vs@ as the type parameters in scope.
withTypeVars :: [(Text, Maybe Bound)] -> Ctx -> Ctx
withTypeVars vs ctx = ctx {ctxTypeVars = Set.fromList (map fst vs), ctxBounds = boundMap vs}

boundMap :: [(Text, Maybe Bound)] -> Map Text Bound
boundMap vs = Map.fromList [(v, b) | (v, Just b) <- vs]

-- | 'withTypeVars' for a lambda's own type parameters (spec 6.1),
-- which add to those of the declaration it is written in.
addTypeVars :: [(Text, Maybe Bound)] -> Ctx -> Ctx
addTypeVars vs ctx =
  ctx
    { ctxTypeVars = ctxTypeVars ctx <> Set.fromList (map fst vs),
      ctxLocalVars = ctxLocalVars ctx <> Set.fromList (map fst vs),
      ctxBounds = ctxBounds ctx <> boundMap vs
    }

-- | The type variables a generic local binding generalized (spec 6.1):
-- its type parameters, renamed apart by where the lambda is written as
-- @T\@line:column@. An @\@@ cannot occur in an identifier, so no source
-- names one, and 'renderType' shows the part before it.
generalizedVars :: Type -> [Text]
generalizedVars t = nub (filter (T.isInfixOf "@") (typeVars t))

-- | A lambda with type parameters is generic, and a function value has
-- no type variables of its own (spec 4.4): it is bound to a name, by
-- a top-level declaration or a binding of a block, which instantiates
-- it at each reference. Anywhere else it is an error.
monoLambda :: Span -> [TypeParam] -> TC ()
monoLambda _ [] = pure ()
monoLambda sp _ =
  abort . diag ETypeIllformed sp $
    "a lambda with type parameters has to be bound to a name: a function value has no type parameters of its own; bind it first, or write it without them"

-- | The bound of a type parameter in scope, if it has one.
boundOf :: Ctx -> Text -> Maybe Bound
boundOf ctx v = Map.lookup v (ctxBounds ctx)

-- | Conformance (spec 4.4) where the type parameters in scope may
-- carry type bounds: one conforms to what its bound conforms to.
conforms :: Ctx -> Type -> Type -> Bool
conforms ctx = conformsUnder upper
  where
    upper v = case boundOf ctx v of
      Just (BoundType u) -> Just u
      _ -> Nothing

-- | A named predicate (spec 4.4), where a type parameter in scope
-- satisfies what its bound entails.
holds :: Ctx -> NamedBound -> Type -> Bool
holds ctx = satisfiesNamed (boundOf ctx)

-- | A use instantiated a bounded type variable at a type outside its
-- bound (spec 4.4).
boundViolation :: Ctx -> Span -> Text -> Text -> Bound -> Type -> Diagnostic
boundViolation ctx sp callee v b t =
  diag ETypeBound sp $
    "'" <> callee <> "' requires " <> varDisplay v <> " to " <> wanted <> ", but here it is " <> renderType t <> hint
  where
    wanted = case b of
      BoundNamed nb -> "be " <> renderNamedBound nb
      BoundType u -> "conform to " <> renderType u
      BoundClass c -> "have an instance of " <> crName c
      BoundAll _ -> "be " <> renderBound b
    hint = case t of
      TyVar w
        | w `Set.member` ctxTypeVars ctx ->
            " (a type parameter has only what its bound gives it; declare it as <"
              <> w <> ": " <> renderBound b <> ">)"
      _ -> case b of
        BoundNamed BOrderable -> " (Number and String are orderable, and a type with an instance orderable<...> in effect here)"
        BoundNamed BStringifiable -> " (only String, Number, Bool and Any are stringifiable; use to_json for structured values)"
        BoundNamed BComparable -> " (functions, handles, Void and Any cannot be compared)"
        BoundNamed BKeyable -> " (only String and Number are keyable)"
        BoundType _ -> ""
        BoundClass c -> " (no instance " <> crName c <> "<" <> renderType t <> "> is in effect here)"
        BoundAll _ -> ""

data St = St
  { stDecls :: Map Key CoreDecl,
    -- | Elaborated alias bodies, with the type parameters the alias
    -- binds (spec 4.2); a reference substitutes its arguments in.
    stAliases :: Map Key ([(Text, Maybe Bound)], Type),
    -- | The contract of each type alias that elaborated (spec 4.7),
    -- with its parameters standing for themselves.
    stAliasContracts :: Map Key (Maybe Contract),
    -- | The contracts of the refined locals in scope, for hover.
    stLocalContracts :: Map Text Contract,
    stActive :: Set Key,
    stHover :: [HoverInfo],
    stCommandUses :: [CommandUse],
    -- | Command tables, built once per module on first use.
    stCommands :: Map FilePath (Map Text CommandEntry),
    -- | Modules whose command table is being built. A command string
    -- elaborated meanwhile was reached from the environment of a
    -- command declaration, which may run nothing (spec ch. 5).
    stCommandsBuilding :: Set FilePath,
    -- | Advisories found so far, most recent first.
    stAdvisories :: [Advisory],
    -- | The declarations being elaborated, innermost first.
    stCurrent :: [Key],
    -- | The probed words each declaration dispatches through.
    stDispatched :: Map Key (Set (FilePath, Text)),
    stSchemaUses :: [SchemaUse],
    -- | Bounds of the type variables generic local bindings generalized
    -- (spec 6.1), by their renamed names ('generalize').
    stLocalBounds :: Map Text Bound,
    -- | The inference variables of the parameters whose types are
    -- being inferred (spec 4.3), by name ('newInferVar').
    stInfer :: Map Text IVar,
    stInferNext :: Int,
    -- | Set while a body is checked only to find what its parameters
    -- are used at ('inferParams'): what that check would record for
    -- editor tooling and advisories is recorded by the check that
    -- follows it instead.
    stQuiet :: Bool,
    stFailures :: Failures,
    stInstanceHeads :: Map Key [Type]
  }

-- | The top-level units (declarations, type aliases, command
-- declarations and imports) that failed. Each contributes its first
-- error, and the others are still checked (spec 14.3). This part of
-- the state outlives an attempt that fails ('recoverTC'): a unit that
-- failed while another was being elaborated failed for good, and the
-- context it failed in may not come again.
data Failures = Failures
  { -- | Errors found so far, most recent first.
    fsErrors :: [Diagnostic],
    -- | Declarations that failed, and are not elaborated again.
    fsDecls :: Set Key,
    -- | Type aliases that failed.
    fsAliases :: Set Key,
    -- | Command words whose declaration or import failed, with the
    -- module whose table they belong to.
    fsWords :: Set (FilePath, Text)
  }

modifyFailures :: (Failures -> Failures) -> TC ()
modifyFailures f = modify (\s -> s {stFailures = f (stFailures s)})

-- | One command word of a module's table (spec ch. 5, 10.9).
data CommandEntry = CommandEntry
  { -- | The word where it was declared, which for an imported word is
    -- in another module.
    ceSpan :: Span,
    -- | The environment, elaborated in the module that declared it.
    -- References in it are resolved, so it can stand at a command
    -- string in any module.
    ceEnv :: Core,
    -- | What selection compares (10.9).
    ceSource :: EnvSource,
    -- | The declaring module and the declaration's position in it. A
    -- declaration reached through two imports is one entry, not two.
    ceOrigin :: (FilePath, Int),
    -- | The command schema the declaration gives the word, if any.
    ceSchema :: Maybe Schema
  }

-- | The identity selection compares (spec 10.9). The environment of a
-- command declaration is an ordinary expression, evaluated when a
-- command runs, so two declarations are known to name one environment
-- only where the text shows it: the same literal environment
-- expression, the same top-level binding, or the same declaration.
data EnvSource
  = SrcLiteral Text
  | SrcBinding Key
  | SrcDecl FilePath Int
  deriving (Show, Eq)

-- | Why elaboration stopped.
data Failure
  = Failed Diagnostic
  | -- | Something it needs failed, and was reported where it failed:
    -- an error that only follows from another is not reported (spec
    -- 14.3).
    DependencyFailed

type TC = StateT St (Either (Failure, Failures))

-- | Record how one command execution expression got its environment.
recordCommandUse :: Span -> Maybe Text -> [Spanned Text] -> [TextPart] -> TC ()
recordCommandUse sp env ws parts =
  unlessQuiet $ modify (\s -> s {stCommandUses = CommandUse sp env ws parts : stCommandUses s})

-- | An environment in the notation of environment expressions (6.7),
-- for display.
renderEnvCore :: Core -> Text
renderEnvCore c = case coreF c of
  CEnv "local" _ -> "#local"
  CEnv "docker" args -> case (lookup "image" args, lookup "dockerfile" args) of
    (Just (Core _ (CStrLit img)), _) -> "#" <> img
    (_, Just (Core _ (CStrLit df))) -> "#" <> recipeSource df
    _ -> "#?"
  CEnv kind _ -> "#" <> kind
  CRunnable base _ -> renderEnvCore base <> "{...}"
  -- An environment named by a binding, or produced by a call, is
  -- shown as what was written: its value exists only at run time.
  CVar (TopRef _ n) -> n
  CApp (Core _ (CVar (TopRef _ n))) _ _ -> n <> "(...)"
  _ -> "#?"

-- | Record a resolved name occurrence for hover (editor tooling).
recordVar :: Span -> Text -> Type -> Maybe Key -> TC ()
recordVar sp n t d =
  unlessQuiet $ do
    -- What a refined binding's contract says of it (spec 4.7).
    k <- case d of
      Nothing -> gets (Map.lookup n . stLocalContracts)
      Just key -> gets (maybe Nothing declContract . Map.lookup key . stDecls)
    modify (\s -> s {stHover = HoverInfo sp n t d Nothing k : stHover s})

-- | Record a reference to the builtin @bn@ for hover.
recordBuiltin :: Span -> Text -> Type -> Text -> TC ()
recordBuiltin sp n t bn =
  unlessQuiet $ modify (\s -> s {stHover = HoverInfo sp n t Nothing (Just bn) Nothing : stHover s})

-- | The contract of a value declaration whose type is refined (spec
-- 4.7): what its value is checked against.
declContract :: CoreDecl -> Maybe Contract
declContract cd = case coreF (cdCore cd) of
  CCheck _ k _ -> Just k
  _ -> Nothing

-- | Local value bindings with their types.
type Locals = Map Text Type

abort :: Diagnostic -> TC a
abort = failWith . Failed

dependencyFailed :: TC a
dependencyFailed = failWith DependencyFailed

failWith :: Failure -> TC a
failWith f = gets stFailures >>= \fs -> lift (Left (f, fs))

-- | Record an advisory diagnostic (spec 14.2); elaboration continues.
advise :: AdvisoryCode -> Span -> Text -> TC ()
advise code sp msg = unlessQuiet $ modify (\s -> s {stAdvisories = Advisory code sp msg : stAdvisories s})

-- | Record something only outside a check made to infer parameter
-- types ('stQuiet').
unlessQuiet :: TC () -> TC ()
unlessQuiet act = gets stQuiet >>= \q -> unless q act

-- | Run @act@ as a check of its own, recording what it finds: a
-- declaration or a command table elaborated on demand from inside a
-- quiet check is elaborated once, for good.
loud :: TC a -> TC a
loud act = do
  q <- gets stQuiet
  modify (\s -> s {stQuiet = False})
  r <- act
  modify (\s -> s {stQuiet = q})
  pure r

-- | Attempt an elaboration, recovering from its diagnostic. Used for
-- bidirectional fallbacks (e.g. inferring one if branch and checking
-- the other, so context-typed calls like @fail(e)@ work in either
-- branch, spec 15.7). A failed dependency is not recovered from: no
-- other way of reading the expression can do without it.
tryTC :: TC a -> TC (Either Diagnostic a)
tryTC action = do
  r <- recoverTC action
  case r of
    Left (Failed d) -> pure (Left d)
    Left DependencyFailed -> dependencyFailed
    Right a -> pure (Right a)

-- | Attempt an elaboration, recovering from any failure. The state
-- goes back to what it was before the attempt, all but the units
-- found to fail meanwhile ('Failures').
recoverTC :: TC a -> TC (Either Failure a)
recoverTC action = do
  st <- get
  case runStateT action st of
    Left (f, fs) -> put st {stFailures = fs} >> pure (Left f)
    Right (a, st') -> put st' >> pure (Right a)

-- | Record the failure of one top-level unit: its error, unless it
-- only followed from another.
recordFailure :: Failure -> TC ()
recordFailure (Failed d) = modifyFailures (\fs -> fs {fsErrors = d : fsErrors fs})
recordFailure DependencyFailed = pure ()

-- | A declaration the scopes name but the program does not hold. Once
-- name resolution has failed (spec 14.3) that follows from an error
-- already reported; otherwise it is an internal error.
missingDecl :: Ctx -> Text -> TC a
missingDecl ctx what
  | ctxNamesFailed ctx = dependencyFailed
  | otherwise = abort (diag ENameUndefined NoSpan ("internal: missing " <> what))

diag :: ErrorCode -> Span -> Text -> Diagnostic
diag code sp = mkDiagnostic code StageStatic sp

mismatch :: Span -> Type -> Type -> TC a
mismatch sp expected actual =
  abort $
    withExpectedActual (renderType expected) (renderType actual) $
      diag ETypeMismatch sp "type mismatch"

-- | An inference variable: the type, or a part of the type, of a
-- parameter written without an annotation, while its function's body
-- is checked to find what it is used at.
data IVar = IVar
  { -- | The parameter it belongs to, for diagnostics.
    ivOrigin :: Text,
    -- | The order it was made in: a check of a body solves only the
    -- variables made since it began ('inferParams').
    ivSerial :: Int,
    -- | The shape a generic use gave it, with variables of its own.
    -- Once it has one, its uses are passed on to those.
    ivShape :: Maybe Type,
    -- | The types it is used at, with where.
    ivUppers :: [(Span, Type)],
    -- | The bounds its uses need of it: named bounds and classes.
    ivBounds :: [Bound],
    -- | The types of the values the body puts where it is, as the
    -- other branches of a choice: what it is when it is used at none.
    ivLowers :: [Type],
    -- | Where a case dispatches on it by type (spec 4.3, 6.4): it is
    -- then to be Any or a union, which only can be dispatched on.
    ivDispatch :: Maybe Span
  }

-- | Inference variables are named @?x%n@: a @?@ cannot begin a type
-- name, so no source writes one.
isInferVar :: Text -> Bool
isInferVar v = "?" `T.isPrefixOf` v

-- | 'show' into 'Text', for counts inside diagnostics.
tshowInt :: Int -> Text
tshowInt = T.pack . show
