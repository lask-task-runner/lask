{-# LANGUAGE OverloadedStrings #-}

-- | Static enumeration of the execution environments a program
-- constructs (spec 11.4), shared by @lask envs@, @lask sync@ and the
-- environment section of function help (spec 11.6).
module Command.Lask.Envs
  ( EnvRef (..),
    HeadImage (..),
    Requirer (..),
    HeadUse (..),
    CommandSite (..),
    collectHeadUses,
    collectEgressGivers,
    collectCommandSites,
    collectEnvRefs,
    collectEnvRefsFrom,
    collectRecipes,
    collectRegistryRefs,
    collectRegistryImages,
    collectEnvReadsFrom,
    readsStdin,
    reachableDecls,
    headImage,
    holdsEnv,
  )
where

import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Core.Access (HeadImage (..), headImage, holdsEnv)
import Language.Lask.Core.AST
import Language.Lask.Elaborate (CoreDecl (..), CoreProgram (..), Key, StaticParams (..))
import Language.Lask.Runtime.Image (Recipe (..), recipeSource)
import Language.Lask.Span (Span (..))
import Language.Lask.Types (Type (..))

-- | An environment a declaration can reach, as @envs list@ names it
-- (spec 11.4): its head, in the notation of 6.7, and its kind.
data EnvRef = EnvRef
  { -- | @#local@, @#golang:1.22@, @#./infra/Dockerfile@.
    refHead :: Text,
    -- | @local@, @registry@ or @recipe@.
    refKind :: Text
  }
  deriving (Show, Eq, Ord)

-- | All environment constructions reachable from the entry module
-- (spec 11.4), including the environments of its command words,
-- declared or imported (spec ch. 5). A command word must be enumerable
-- and materializable even when no task uses it, because @lask cmd@ can
-- invoke it (spec 11.8).
collectEnvRefs :: CoreProgram -> [EnvRef]
collectEnvRefs core = concatMap envRefsIn (reachableCores core)

-- | The environments of the entry module's command words, declared or
-- imported.
commandEnvs :: CoreProgram -> [Core]
commandEnvs core = Map.elems (Map.findWithDefault Map.empty (cpEntry core) (cpCommands core))

-- | Every expression the program can evaluate (spec 10.3, 11.4): the
-- entry module's declarations and the environments of its command
-- words, with every top-level declaration they reach, in any module.
-- A declaration of an imported module that nothing reachable
-- references is left out, so the images it names are not required.
reachableCores :: CoreProgram -> [Core]
reachableCores core = map cdCore (reachableFrom core roots) <> envs
  where
    envs = commandEnvs core
    roots =
      cpRoots core
        <> [(p, n) | c <- envs, CVar (TopRef p n) <- map coreF (c : descendants c)]

-- | The environments reachable from one declaration: its own
-- environment expressions plus those of every top-level declaration
-- it can reach. Reachability is an over-approximation (spec 11.4) —
-- every referenced declaration counts, whether or not it is actually
-- called.
collectEnvRefsFrom :: CoreProgram -> Key -> [EnvRef]
collectEnvRefsFrom core start = concatMap declEnvRefs (reachableDecls core start)

-- | The declarations reachable from one: itself and every top-level
-- declaration it refers to, transitively.
reachableDecls :: CoreProgram -> Key -> [CoreDecl]
reachableDecls core start = reachableFrom core [start]

-- | The declarations reachable from several: themselves and every
-- top-level declaration they refer to, transitively.
reachableFrom :: CoreProgram -> [Key] -> [CoreDecl]
reachableFrom core starts = go Set.empty starts
  where
    go :: Set Key -> [Key] -> [CoreDecl]
    go _ [] = []
    go seen (k : rest)
      | k `Set.member` seen = go seen rest
      | otherwise = case Map.lookup k (cpDecls core) of
          Nothing -> go (Set.insert k seen) rest
          Just cd -> cd : go (Set.insert k seen) (topRefs (cdCore cd) <> rest)

    topRefs c =
      [(p, n) | CVar (TopRef p n) <- map coreF (c : descendants c)]

-- | Whether a declaration can reach the @stdin@ reference (spec 9.3):
-- whether it, or anything it refers to, names @stdin@, here or in the
-- environments of the program's command declarations.
readsStdin :: CoreProgram -> Key -> Bool
readsStdin core start =
  any names (map cdCore (reachableFrom core (start : envRefs)) <> envs)
  where
    envs = commandEnvs core
    envRefs = [(p, n) | c <- envs, CVar (TopRef p n) <- map coreF (c : descendants c)]
    names c = or [True | CVar (BuiltinRef "stdin") <- map coreF (c : descendants c)]

-- | The environment variables a declaration can read by name (spec
-- 11.10): the literal names given to @get_env@, @find_env@ and
-- @get_env_or@ in everything it reaches, and in the environments of
-- the program's command declarations, which its commands may run in.
-- 'Nothing' when a name is computed, or one of these built-ins is
-- passed as a value: then any variable may be read.
collectEnvReadsFrom :: CoreProgram -> Key -> Maybe (Set Text)
collectEnvReadsFrom core start =
  fmap Set.fromList . sequence $
    concatMap (readsIn . cdCore) (reachableDecls core start) <> concatMap readsIn (commandEnvs core)
  where
    readers = ["get_env", "find_env", "get_env_or"] :: [Text]
    readsIn c = case coreF c of
      CApp (Core _ (CVar (BuiltinRef n))) args kws
        | n `elem` readers ->
            ( case args of
                Core _ (CStrLit name) : _ -> Just name
                _ -> Nothing
            )
              : concatMap readsIn (args <> map snd kws)
      CVar (BuiltinRef n) | n `elem` readers -> [Nothing]
      _ -> concatMap readsIn (children c)

declEnvRefs :: CoreDecl -> [EnvRef]
declEnvRefs cd = envRefsIn (cdCore cd)

-- | Every environment expression within a core expression, keyword
-- defaults of its lambdas included.
envRefsIn :: Core -> [EnvRef]
envRefsIn c = case coreF c of
  CEnv kind args -> mkRef kind args : concatMap (envRefsIn . snd) args
  _ -> concatMap envRefsIn (children c)

mkRef :: Text -> [(Text, Core)] -> EnvRef
mkRef kind args = case kind of
  "docker" -> case (lookup "image" args, lookup "dockerfile" args) of
    (Just (Core _ (CStrLit img)), _) -> EnvRef ("#" <> img) "registry"
    (_, Just (Core _ (CStrLit df))) -> EnvRef ("#" <> recipeSource df) "recipe"
    _ -> EnvRef "#?" "registry"
  _ -> EnvRef ("#" <> kind) kind

-- | Every sub-expression of a core node, transitively.
descendants :: Core -> [Core]
descendants c = let cs = children c in cs <> concatMap descendants cs

children :: Core -> [Core]
children = coreChildren

-- | Where a head is written, for the REQUIRED BY column of
-- @lask envs list@ and @lask sync@: the module, the declaration (or
-- the command words of the entry module whose environment it is), and
-- the keyword parameter whose default it is, if any.
data Requirer = Requirer
  { rqModule :: FilePath,
    rqWhat :: Text,
    rqDefault :: Maybe Text
  }
  deriving (Show, Eq, Ord)

-- | One head, and where it is written.
data HeadUse = HeadUse
  { huImage :: HeadImage,
    huBy :: Requirer
  }
  deriving (Show, Eq, Ord)

-- | Every head the program can evaluate (spec 10.3, 11.4), with where
-- it is written. With a declaration, only what it reaches.
collectHeadUses :: CoreProgram -> Maybe Key -> [HeadUse]
collectHeadUses core scope = [HeadUse i by | (i, by) <- collectWritten core scope image]
  where
    image c = case coreF c of
      CEnv "local" _ -> Just HeadLocal
      CEnv "docker" args -> headImage args
      _ -> Nothing

-- | Where egress is given, other than as a literal @null@ (spec 10.3,
-- 10.12): what requires the egress proxy. With a declaration, only
-- what it reaches.
collectEgressGivers :: CoreProgram -> Maybe Key -> [Requirer]
collectEgressGivers core scope = Set.toList (Set.fromList (map snd (collectWritten core scope gives)))
  where
    gives c = case coreF c of
      CRunnable _ opts | Just o <- lookup "egress" opts, coreF o /= CNull -> Just ()
      _ -> Nothing

-- | What a function finds in the expressions the program can evaluate,
-- or that a declaration reaches, with where each is written.
--
-- A find is counted where it is written. Dispatch (10.9) copies the
-- environment of a command word into every command string that uses
-- it, so the same one is found again in each declaration that runs
-- the word; those copies carry the span of the original in the command
-- declaration, and are attributed to it.
collectWritten :: (Ord a) => CoreProgram -> Maybe Key -> (Core -> Maybe a) -> [(a, Requirer)]
collectWritten core scope find = dedupe $ case scope of
  Just key -> concatMap inDecl (reachableDecls core key)
  Nothing ->
    concatMap inDecl (reachableFrom core roots)
      <> concat
        [ writtenIn find (Requirer (cpEntry core) ("command " <> w) Nothing) c
        | (w, c) <- Map.toList commands
        ]
  where
    dedupe found =
      Set.toList . Set.fromList $
        [ (a, pick group)
        | ((_, a), group) <- Map.toList (Map.fromListWith (<>) [((sp, a), [by]) | (sp, a, by) <- found, sp /= NoSpan])
        ]
          <> [(a, by) | (NoSpan, a, by) <- found]
    -- The command declaration a copy came from, when it is among them.
    pick group = case [by | by <- group, "command " `T.isPrefixOf` rqWhat by] of
      by : _ -> by
      [] -> minimum group
    commands = Map.findWithDefault Map.empty (cpEntry core) (cpCommands core)
    roots =
      cpRoots core
        <> [(p, n) | c <- Map.elems commands, CVar (TopRef p n) <- map coreF (c : descendants c)]
    inDecl cd = writtenIn find (Requirer (cdModule cd) (cdName cd) Nothing) (cdCore cd)

-- | What a function finds within a core expression, with the span of
-- each. One in the default of a keyword parameter is marked with the
-- parameter, since it is required whether or not a caller passes
-- another (spec 10.3).
writtenIn :: (Core -> Maybe a) -> Requirer -> Core -> [(Span, a, Requirer)]
writtenIn find by c =
  [(coreSpan c, a, by) | Just a <- [find c]] <> case coreF c of
    CLam lam ->
      concat [writtenIn find by {rqDefault = Just k} d | (k, Just d) <- lamKeywords lam]
        <> writtenIn find by (lamBody lam)
    _ -> concatMap (writtenIn find by) (children c)

-- | Every registry reference the program requires (spec 10.3): those
-- named by the heads reachable from its entry module. Every reference
-- is written as a head (6.7), so none is left out.
collectRegistryRefs :: CoreProgram -> [Text]
collectRegistryRefs = Set.toList . Set.fromList . map fst . collectRegistryImages

-- | Every registry reference the program requires, with the platform
-- each head names it for (spec 10.3). 'Nothing' is the daemon's own.
collectRegistryImages :: CoreProgram -> [(Text, Maybe Text)]
collectRegistryImages core =
  Set.toList (Set.fromList [(ref, p) | HeadUse (HeadRegistry ref p) _ <- collectHeadUses core Nothing])

-- | Every recipe environment the program requires (spec 10.2, 10.3).
-- The context defaults to the Dockerfile's directory, and the build
-- arguments and the platform are carried because the recipe hash
-- covers them (10.3).
collectRecipes :: CoreProgram -> [Recipe]
collectRecipes core =
  Set.toList (Set.fromList [r | HeadUse (HeadRecipe r) _ <- collectHeadUses core Nothing])



-- Commands -------------------------------------------------------------------

-- | One command execution the program can reach (spec 11.4): a command
-- execution expression, or a call of @run@, with the heads its
-- environment may be and whether a caller can supply it.
data CommandSite = CommandSite
  { csModule :: FilePath,
    csDecl :: Text,
    -- | The span of the expression, which the elaborator's record of
    -- the command string is keyed by.
    csSpan :: Span,
    -- | The environment expression: the one written, or the one
    -- dispatch copied from a command declaration (10.9).
    csEnv :: Core,
    csHeads :: Set HeadImage,
    csDynamic :: Bool
  }
  deriving (Show)

-- | What an expression can evaluate to, as far as environments go: the
-- heads it reaches, and whether a parameter that can hold an
-- environment flows into it.
data Reach = Reach (Set HeadImage) Bool

instance Semigroup Reach where
  Reach a x <> Reach b y = Reach (Set.union a b) (x || y)

instance Monoid Reach where
  mempty = Reach Set.empty False

-- | Every command execution reachable from the entry module, or with a
-- declaration, from it, in the declarations of 'collectHeadUses'.
collectCommandSites :: CoreProgram -> Maybe Key -> [CommandSite]
collectCommandSites core scope = concatMap declSites decls
  where
    decls = case scope of
      Just key -> reachableDecls core key
      Nothing -> reachableFrom core (cpRoots core)

    declSites cd = case coreF (cdCore cd) of
      CLam lam -> walkLam cd (cdParams cd) Map.empty lam
      _ -> walk cd Map.empty (cdCore cd)

    walk cd env c = case coreF c of
      CApp (Core _ (CVar (BuiltinRef "run"))) (envC : rest) kws ->
        let Reach heads dyn = reach Set.empty env envC
         in CommandSite (cdModule cd) (cdName cd) (coreSpan c) envC heads dyn
              : concatMap (walk cd env) (envC : rest <> map snd kws)
      -- The session a with_container body is given runs in the
      -- environment the call opens it on (spec 15.5).
      CApp (Core _ (CVar (BuiltinRef "with_container"))) [envC, Core _ (CLam lam)] []
        | box : _ <- lamPositional lam ->
            walk cd env envC
              <> walk cd (Map.insert box (reach Set.empty env envC) env) (lamBody lam)
      CLam lam -> walkLam cd Nothing env lam
      CDo stmts -> walkStmts cd env stmts
      _ -> concatMap (walk cd env) (children c)

    walkStmts _ _ [] = []
    walkStmts cd env (CSBind x e : more) = walk cd env e <> walkStmts cd (Map.insert x (reach Set.empty env e) env) more
    walkStmts cd env (CSExpr e : more) = walk cd env e <> walkStmts cd env more

    walkLam cd params env lam =
      concatMap (walk cd env) [d | (_, Just d) <- lamKeywords lam]
        <> walk cd (bindParams params env lam) (lamBody lam)

    -- What each parameter of a lambda can hold. A parameter whose type
    -- can hold an environment is supplied by a caller, which is not
    -- followed; its default is, and a required keyword parameter has
    -- none, so its type alone decides. A keyword parameter of a lambda that is
    -- not a declaration has no type here, and counts as one when its
    -- default names an environment.
    bindParams params env lam =
      Map.union
        ( Map.fromList $
            [(n, Reach Set.empty (holdsEnv t)) | (n, t) <- positional]
              <> [(n, Reach Set.empty (holdsEnv t)) | Just (n, t) <- [variadic]]
              <> [ (k, Reach heads (maybe (not (Set.null heads)) holdsEnv (lookup k keywordTypes)))
                 | (k, d) <- lamKeywords lam,
                   let Reach heads _ = maybe mempty (reach Set.empty env) d
                 ]
        )
        env
      where
        (positional, variadic, keywordTypes) = case params of
          Just sp -> (spPositional sp, fmap (fmap TyArray) (spVariadic sp), spKeywords sp)
          Nothing -> case lamType lam of
            TyFun ts _ -> (zip (lamPositional lam) ts, Nothing, [])
            _ -> ([], Nothing, [])

    reach seen env c = case coreF c of
      CEnv "local" _ -> Reach (Set.singleton HeadLocal) False
      CEnv "docker" args -> Reach (maybe Set.empty Set.singleton (headImage args)) False
      CVar (LocalRef x) -> Map.findWithDefault mempty x env
      -- A value binding reaches what its expression does; a function
      -- named as a value, everything it can reach.
      CVar (TopRef p n)
        | Just cd <- Map.lookup (p, n) (cpDecls core),
          not (isLam (cdCore cd)),
          (p, n) `Set.notMember` seen ->
            reach (Set.insert (p, n) seen) Map.empty (cdCore cd)
        | otherwise -> topReach (p, n)
      -- A call of a top-level function reaches what its arguments do,
      -- and what the function does with the defaults the call leaves.
      CApp (Core _ (CVar (TopRef p n))) pos kws
        | Just cd <- Map.lookup (p, n) (cpDecls core),
          CLam lam <- coreF (cdCore cd),
          (p, n) `Set.notMember` seen ->
            let seen' = Set.insert (p, n) seen
             in foldMap (reach seen env) (pos <> map snd kws)
                  <> mconcat [reach seen' Map.empty d | (k, Just d) <- lamKeywords lam, k `notElem` map fst kws]
                  <> reach seen' Map.empty (lamBody lam)
      -- An entry of a top-level map or record named by a literal key
      -- reaches only what that entry does.
      CIndex _ (Core _ (CVar (TopRef p n))) (Core _ (CStrLit k))
        | Just e <- entry (p, n) k -> reach seen env e
      CDot (Core _ (CVar (TopRef p n))) k
        | Just e <- entry (p, n) k -> reach seen env e
      CDo stmts -> reachStmts seen env stmts
      _ -> foldMap (reach seen env) (children c)

    entry key k = case coreF . cdCore <$> Map.lookup key (cpDecls core) of
      Just (CMapLit kvs) -> lookup k kvs
      Just (CRecordLit kvs) -> lookup k kvs
      _ -> Nothing

    reachStmts _ _ [] = mempty
    reachStmts seen env (CSBind x e : more) = let r = reach seen env e in r <> reachStmts seen (Map.insert x r env) more
    reachStmts seen env (CSExpr e : more) = reach seen env e <> reachStmts seen env more

    isLam c = case coreF c of
      CLam _ -> True
      _ -> False

    topReach key = Reach (Set.fromList (map huImage (collectHeadUses core (Just key)))) False
