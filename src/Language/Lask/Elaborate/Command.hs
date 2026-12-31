{-# LANGUAGE OverloadedStrings #-}

-- | Commands (spec 6.6): command execution expressions, the command
-- declarations of a module and the dispatch that gives a command string
-- its environment (ch. 5, 10.9), and environment expressions (6.7, 10.2).
module Language.Lask.Elaborate.Command
  ( elabCommand,
    checkShellSyntax,
    CommandSite (..),
    moduleCommandSites,
    declaredEnv,
    reachableEffect,
    envSource,
    envKey,
    declaredSchemas,
    staticValue,
    recordDispatched,
    checkSchemas,
    commandTable,
    buildCommandTable,
    dispatchEnv,
    recipePath,
    EnvHead (..),
    classifyHead,
    dockerRunOptions,
    imageOptionNames,
    runOptionNames,
    elabEnv,
    elabRunnable,
    unknownEnvOption,
    removedDocker,
    bindEnvOptions,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (foldM, unless, when)
import Control.Monad.State.Strict (gets, modify)
import Data.Bifunctor (first)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Access (Mode (..), accessTable, parseEgressEntry, parseMode, validateBaseMount)
import Language.Lask.Builtins.Names (effectfulBuiltinNames)
import Language.Lask.Builtins.Shell (escapeCommand)
import Language.Lask.CommandSchema (Finding (..), Schema, Static (..), StaticF (..), checkCommand, fromStatic)
import Language.Lask.Core.AST
import Language.Lask.Diagnostic
import Language.Lask.Elaborate.Knot
import Language.Lask.Elaborate.Monad
import Language.Lask.Elaborate.Infer
import Language.Lask.ErrorCode
import Language.Lask.Lexer.Token (CmdStream (..), Spanned (..))
import Language.Lask.Module.Loader (LoadedModule (..), Program (..), collapseDots)
import Language.Lask.Span (Position (..), Span (..))
import Language.Lask.Suggest (suggest)
import Language.Lask.Syntax.AST
import Language.Lask.Syntax.CommandWords (Analysis (..), CommandWord (..), commandWords, validCommandName)
import Language.Lask.Syntax.Shell (ShellReading (..), ShellWord (..), SimpleCommand (..), readShell)
import Language.Lask.Deps.Cache (inCache)
import Language.Lask.Types
import System.FilePath (isAbsolute, joinPath, normalise, splitDirectories, takeDirectory, (</>))

-- Commands (spec 6.6) ---------------------------------------------------------------------

elabCommand ::
  Ctx ->
  FilePath ->
  Locals ->
  Span ->
  CmdStream ->
  Maybe Expr ->
  [TextPart] ->
  TC (Core, Type)
elabCommand ctx path locals sp stream mEnv parts = do
  ((cmdCore, refused), _) <- first escapeCommand <$> elabString ctx path locals sp parts
  -- The shell syntax is checked before dispatch (6.6), whose own
  -- reading cannot segment a string with an open region.
  let reading = readShell parts
  checkShellSyntax sp reading
  checkHoles sp refused
  (envCore, shownEnv, viaWords) <- case mEnv of
    Just envExpr -> do
      (c, t) <- infer ctx path locals envExpr
      envOk <- conformsM ctx (exprSpan envExpr) t TyRunnable
      unless envOk $
        abort . withExpectedActual "Runnable" (renderType t) $
          diag ETypeCommandEnv (exprSpan envExpr) "command environment must be an Environment or a Runnable"
      pure (c, Nothing, [])
    Nothing -> do
      (c, ws) <- dispatchEnv ctx path sp parts
      tbl <- commandTable ctx path
      case ws of
        Spanned _ w : _
          | Just entry <- Map.lookup w tbl -> checkSchemas ctx path sp reading (ceSource entry)
        _ -> pure ()
      recordDispatched [(path, w) | Spanned _ w <- ws]
      pure (c, Just (renderEnvCore c), ws)
  recordCommandUse sp shownEnv viaWords parts
  let call = Core sp (CApp (Core sp (CVar (BuiltinRef "run"))) [envCore, cmdCore] [])
  case stream of
    StreamAll -> pure (call, commandResultType)
    StreamOut -> pure (streamSelect call "stdout", TyString)
    StreamErr -> pure (streamSelect call "stderr", TyString)
  where
    -- do { r = run(...);
    --      if (r.code == 0) { r.<stream> } else { fail({code: r.code, message: r.stderr}) } }
    streamSelect call field =
      let r = "%r"
          rv = Core sp (CVar (LocalRef r))
          cond = Core sp (CBin PEq (Core sp (CDot rv "code")) (Core sp (CNumber 0)))
          okBranch = Core sp (CDot rv field)
          errRecord =
            Core sp $
              CRecordLit
                [ ("code", Core sp (CDot rv "code")),
                  ("message", Core sp (CDot rv "stderr"))
                ]
          -- %commandFail is an internal builtin: like fail, but
          -- tagged E-RUNTIME-COMMAND-NONZERO for diagnostics (14.5).
          failCall = Core sp (CApp (Core sp (CVar (BuiltinRef "%commandFail"))) [errRecord] [])
       in Core sp (CDo [CSBind r call, CSExpr (Core sp (CIf cond okBranch failCall))])

-- | A command string must be well formed as POSIX shell syntax, as far
-- as its reading goes (6.6).
checkShellSyntax :: Span -> ShellReading -> TC ()
checkShellSyntax sp reading = case srProblem reading of
  Nothing -> pure ()
  Just (psp, why) ->
    abort . diag ETypeCommandSyntax (if psp == NoSpan then sp else psp) $
      "this command is not valid shell syntax: " <> why

-- | A hole stands where its value can be escaped to reach the command
-- as text (6.6).
checkHoles :: Span -> [(Span, Text)] -> TC ()
checkHoles sp refused = case refused of
  [] -> pure ()
  (at, why) : _ ->
    abort . diag ETypeCommandSyntax (if at == NoSpan then sp else at) $
      "a value cannot be written " <> why

-- Command declarations and dispatch (spec ch. 5, 10.9) -----------------------

-- | Where a module's command words come from: its own declarations,
-- with their positions, and its imports and re-exports of command
-- words, with the module they name. In source order.
data CommandSite
  = SiteDecl Int [Spanned Text] Expr (Maybe Expr)
  | SiteImport [Spanned Text] FilePath

moduleCommandSites :: Ctx -> FilePath -> [CommandSite]
moduleCommandSites ctx path = case Map.lookup path (progModules (ctxProg ctx)) of
  Nothing -> []
  Just lm ->
    [ site
    | (i, Decl _ f) <- zip [0 ..] (moduleDecls (lmModule lm)),
      site <- case f of
        DCommand ns e sch -> [SiteDecl i ns e sch]
        DImportCommands ns p -> [SiteImport ns (importKey lm p)]
        DExportCommandsFrom ns p -> [SiteImport ns (importKey lm p)]
        _ -> []
    ]
  where
    importKey lm p = Map.findWithDefault (T.unpack p) p (lmImportKeys lm)

-- | The environment of a command declaration (spec ch. 5): any
-- expression of type Environment, provided it can reach no effect.
-- The restriction is what lets @lask cmd@ evaluate it without running
-- anything, and what keeps it meaning the same wherever it is used.
declaredEnv :: Ctx -> FilePath -> Expr -> TC Core
declaredEnv ctx path e = do
  (c, t) <- infer ctx path Map.empty e
  unless (conforms ctx t TyRunnable) $
    abort . withExpectedActual "Runnable" (renderType t) $
      diag ETypeCommandEnv (exprSpan e) "the environment of a command declaration must be an Environment or a Runnable"
  effect <- reachableEffect ctx c
  case effect of
    Nothing -> pure c
    Just (via, n) ->
      abort . diag ETypeCommandEffect (exprSpan e) $
        "the environment of a command declaration must not have effects, but "
          <> maybe "it" (\v -> "'" <> v <> "'") via
          <> " can reach '"
          <> n
          <> "'; compute the environment from values alone, or give it at the command with $[...]"

-- | The first effectful builtin (15.1, 9.3) an expression can reach,
-- directly or through the top-level declarations it references, with
-- the first of those declarations on the way. Reachability
-- over-approximates as enumeration does (11.4): a reference counts
-- whether or not it is ever called.
reachableEffect :: Ctx -> Core -> TC (Maybe (Maybe Text, Text))
reachableEffect ctx root = go Set.empty [(Nothing, root)]
  where
    go _ [] = pure Nothing
    go seen ((via, c) : rest) = case coreF c of
      CVar (BuiltinRef n)
        | n `Set.member` effectfulBuiltinNames -> pure (Just (via, n))
      CVar (TopRef p n)
        | not (Set.member (p, n) seen) -> do
            cd <- demandDecl ctx (p, n)
            go (Set.insert (p, n) seen) ((via <|> Just n, cdCore cd) : rest)
      _ -> go seen ([(via, x) | x <- coreChildren c] <> rest)

-- | What selection compares for a declaration's environment (10.9):
-- a literal environment expression, reached directly or through
-- bindings, by its value; otherwise the last binding on the way; and
-- failing that, the declaration itself.
envSource :: Ctx -> FilePath -> Int -> Core -> TC EnvSource
envSource ctx path idx = walk Set.empty Nothing
  where
    walk seen lastBinding c = case coreF c of
      CEnv {}
        | literalEnv c -> pure (SrcLiteral (envKey c))
      CRunnable {}
        | literalEnv c -> pure (SrcLiteral (envKey c))
      CVar (TopRef p n)
        | not (Set.member (p, n) seen) -> do
            cd <- demandDecl ctx (p, n)
            walk (Set.insert (p, n) seen) (Just (p, n)) (cdCore cd)
      _ -> pure (maybe (SrcDecl path idx) SrcBinding lastBinding)

    literalEnv c = case coreF c of
      CEnv _ args -> all (literal . snd) args
      CRunnable base args -> literalEnv base && all (literal . snd) args
      _ -> False
    literal c = case coreF c of
      CStrLit _ -> True
      CNumber _ -> True
      CBool _ -> True
      CNull -> True
      CArray es -> all literal es
      CMapLit kvs -> all (literal . snd) kvs
      _ -> False

-- | A canonical rendering of a literal environment, for the structural
-- equality selection compares (spec 10.9). Spans are not part of it,
-- so two declarations naming the same environment agree.
envKey :: Core -> Text
envKey c = case coreF c of
  -- Arguments and table entries are keyed in name order, not in the
  -- order they were written: two declarations that pass the same
  -- options in a different order denote the same environment, and
  -- selection compares environment values (10.9).
  CEnv kind args -> kind <> "(" <> T.intercalate "," [k <> "=" <> envKey v | (k, v) <- sortOn fst args] <> ")"
  -- A runnable runs as its environment with the options merged in,
  -- so it is keyed as one argument list: #a{m: 1} and the same
  -- environment written with that option compare equal (spec 8.8).
  CRunnable base args -> case coreF base of
    CEnv kind eargs -> envKey (base {coreF = CEnv kind (eargs <> args)})
    _ -> T.pack (show (coreF base))
  CStrLit t -> "\"" <> t <> "\""
  CNumber n -> T.pack (show n)
  CBool b -> if b then "true" else "false"
  CNull -> "null"
  CArray es -> "[" <> T.intercalate "," (map envKey es) <> "]"
  CMapLit kvs -> "{" <> T.intercalate "," [k <> ":" <> envKey v | (k, v) <- sortOn fst kvs] <> "}"
  other -> T.pack (show other)

-- | The command schemas of a declaration (spec appendix A): a
-- @Map\<String, CommandSchema\>@ keyed by words of the declaration, known
-- without evaluation.
declaredSchemas :: Ctx -> FilePath -> [Spanned Text] -> Expr -> TC (Map Text Schema)
declaredSchemas ctx path names e = do
  c <- check ctx path Map.empty e (TyMap TyString commandSchemaType)
  Static sp v <- staticValue ctx c
  entries <- case v of
    VObject kvs -> pure kvs
    _ -> abort (diag ETypeCommandSchema sp "the schemas of a command declaration must be a map keyed by its command words")
  let declared = [n | Spanned _ n <- names]
      -- A map written here names words of this declaration; one a
      -- top-level value holds may give other words too (spec ch. 5).
      written = case coreF c of
        CMapLit _ -> True
        _ -> False
  Map.fromList
    <$> mapM
      ( \(k, s@(Static ssp _)) -> do
          unless (k `elem` declared || not written) $
            abort . suggesting k declared $
              diag ETypeCommandSchema (orSpan ssp) ("'" <> k <> "' is not a command word of this declaration")
          case fromStatic s of
            Left (esp, why) ->
              abort (diag ETypeCommandSchema (orSpan (if esp == NoSpan then ssp else esp)) ("invalid command schema for '" <> k <> "': " <> why))
            Right schema -> pure (k, schema)
      )
      [entry | entry@(k, _) <- entries, k `elem` declared || written]
  where
    orSpan s = if s == NoSpan then exprSpan e else s

-- | A value written with literals and references to top-level values
-- alone (spec ch. 5), read without evaluating anything.
staticValue :: Ctx -> Core -> TC Static
staticValue ctx = go Set.empty
  where
    go seen c =
      let sp = coreSpan c
          here = pure . Static sp
       in case coreF c of
            CNull -> here VNull
            CBool b -> here (VBool b)
            CNumber n -> here (VNumber (realToFrac n))
            CStrLit t -> here (VString t)
            CStr ps | Just ts <- traverse textPart ps -> here (VString (T.concat ts))
            CArray es -> Static sp . VArray <$> mapM (go seen) es
            CMapLit kvs -> Static sp . VObject <$> mapM (traverse (go seen)) kvs
            CRecordLit kvs -> Static sp . VObject <$> mapM (traverse (go seen)) kvs
            CVar (TopRef p n)
              | not (Set.member (p, n) seen) -> do
                  cd <- demandDecl ctx (p, n)
                  go (Set.insert (p, n) seen) (cdCore cd)
            _ ->
              abort . diag ETypeCommandSchema sp $
                "a command schema must be written with literals and references to top-level values, and this part is computed"
    textPart (CPText t) = Just t
    textPart (CPExpr _) = Nothing

-- | Record the command words a command string of the declaration
-- being elaborated dispatches through, for the check before a run
-- (spec ch. 5).
recordDispatched :: [(FilePath, Text)] -> TC ()
recordDispatched [] = pure ()
recordDispatched ws = do
  current <- gets stCurrent
  case current of
    key : _ ->
      modify $ \s ->
        s {stDispatched = Map.insertWith Set.union key (Set.fromList ws) (stDispatched s)}
    [] -> pure ()

-- | Check the simple commands of a dispatched command string against
-- the schemas of the declarations that selected its environment (spec
-- ch. 5). A command word declared elsewhere, or not plainly written,
-- is not checked.
checkSchemas :: Ctx -> FilePath -> Span -> ShellReading -> EnvSource -> TC ()
checkSchemas ctx path sp reading src = do
  tbl <- commandTable ctx path
  mapM_ (one tbl) (srCommands reading)
  where
    one tbl cmd =
      let n = scName cmd
          word = swPrefix n
       in case Map.lookup word tbl of
            Just entry
              | swLiteral n,
                swPlain n,
                not (T.any (== '/') word),
                ceSource entry == src,
                Just schema <- ceSchema entry -> do
                  unlessQuiet $ modify (\s -> s {stSchemaUses = SchemaUse word schema cmd : stSchemaUses s})
                  case checkCommand schema word cmd of
                    f : _
                      | fdSure f -> abort (diag ETypeCommandOption (at (fdSpan f)) (fdMessage f))
                      | otherwise -> advise WCommandOption (at (fdSpan f)) (fdMessage f)
                    [] -> pure ()
            _ -> pure ()
    at s = if s == NoSpan then sp else s

-- | The module's command words and the environments they name, built
-- once per module and then cached.
commandTable :: Ctx -> FilePath -> TC (Map Text CommandEntry)
commandTable ctx path = do
  cached <- gets stCommands
  case Map.lookup path cached of
    Just table -> pure table
    Nothing -> do
      modify (\st -> st {stCommandsBuilding = Set.insert path (stCommandsBuilding st)})
      table <- loud (buildCommandTable ctx path)
      modify $ \st ->
        st
          { stCommands = Map.insert path table (stCommands st),
            stCommandsBuilding = Set.delete path (stCommandsBuilding st)
          }
      pure table

-- Each declaration and import is a unit of its own (spec 14.3): one
-- that fails leaves its words out of the table, and marks them failed
-- so that a command string using one reports nothing more.
buildCommandTable :: Ctx -> FilePath -> TC (Map Text CommandEntry)
buildCommandTable ctx path = foldM recoverSite Map.empty (moduleCommandSites ctx path)
  where
    recoverSite tbl site = do
      failed <- gets (fsWords . stFailures)
      let names = siteNames site
      if any (\(Spanned _ n) -> (path, n) `Set.member` failed) names
        then pure tbl
        else do
          r <- recoverTC (addSite tbl site)
          case r of
            Right tbl' -> pure tbl'
            Left f -> do
              recordFailure f
              -- A word the table already has keeps its entry: the
              -- earlier declaration of a duplicate is not the one at
              -- fault.
              let lost = [(path, n) | Spanned _ n <- names, not (Map.member n tbl)]
              modifyFailures (\fs -> fs {fsWords = Set.union (Set.fromList lost) (fsWords fs)})
              pure tbl

    siteNames (SiteDecl _ names _ _) = names
    siteNames (SiteImport names _) = names

    addSite tbl (SiteDecl i names envExpr schemaExpr) = do
      env <- declaredEnv ctx path envExpr
      src <- envSource ctx path i env
      schemas <- maybe (pure Map.empty) (declaredSchemas ctx path names) schemaExpr
      foldM (addDeclared env src i schemas) tbl names
    addSite tbl (SiteImport names key) = do
      target <- commandTable ctx key
      foldM (addImported key target) tbl names

    addDeclared env src i schemas tbl (Spanned sp n) = do
      unless (validCommandName n) $
        abort . diag ETypeCommandName sp $
          "'" <> n <> "' could never be recognized as a command word in a command string"
      when (Map.member n tbl) $ abort (duplicate sp n)
      pure (Map.insert n (CommandEntry sp env src (path, i) (Map.lookup n schemas)) tbl)

    -- The resolver has already checked that the target exports the
    -- word. The same declaration reached along two import paths is
    -- one entry; anything else under the same word is a duplicate.
    addImported key target tbl (Spanned sp n) = case Map.lookup n target of
      Nothing -> do
        -- A word whose declaration failed in the module it comes from
        -- has been reported there.
        failed <- gets (fsWords . stFailures)
        when ((key, n) `Set.member` failed) dependencyFailed
        abort . suggesting n (Map.keys target) $
          diag ENameUndefined sp ("module exports no command '" <> n <> "'")
      Just entry -> case Map.lookup n tbl of
        Just prev
          | ceOrigin prev == ceOrigin entry -> pure tbl
          | otherwise -> abort (duplicate sp n)
        Nothing -> pure (Map.insert n entry tbl)

    duplicate sp n =
      diag ETypeCommandDuplicate sp ("command '" <> n <> "' is declared or imported more than once")

-- | The environment of a command execution expression that carries no
-- environment specification, with the command words that selected it
-- (spec 10.9).
dispatchEnv :: Ctx -> FilePath -> Span -> [TextPart] -> TC (Core, [Spanned Text])
dispatchEnv ctx path sp parts = do
  building <- gets stCommandsBuilding
  when (path `Set.member` building) $
    abort . diag ETypeCommandEffect sp $
      "this command is reached from the environment of a command declaration, "
        <> "which must not run commands"
  tbl <- commandTable ctx path
  failed <- gets (fsWords . stFailures)
  case commandWords parts of
    NotAnalysable _ why ->
      abort . diag ETypeCommandNoEnv sp $
        "the command string could not be segmented (" <> why <> "), so no command word could be read; "
          <> "give the environment explicitly with $[...]"
    -- A word whose declaration failed could have selected the
    -- environment: what else is wrong here follows from that.
    Analysed ws
      | any (\w -> cwCandidate w && (path, cwText w) `Set.member` failed) ws -> dependencyFailed
    Analysed ws -> case [(w, e) | w <- ws, cwCandidate w, Just e <- [Map.lookup (cwText w) tbl]] of
      [] ->
        abort . suggestingAny [cwText w | w <- ws, cwCandidate w] (Map.keys tbl) $
          diag ETypeCommandNoEnv sp (noneMessage ws)
      matched@((w0, e0) : more) -> case [(w, e) | (w, e) <- more, ceSource e /= ceSource e0] of
        [] -> do
          misspelt tbl ws
          pure (ceEnv e0, [Spanned (cwSpan w) (cwText w) | (w, _) <- matched])
        ((w1, e1) : _) ->
          abort . diag ETypeCommandConflict sp $
            "this command runs both "
              <> describe w0 e0
              <> " and "
              <> describe w1 e1
              <> ", which are not known to be one environment; a command string is one process in one environment, "
              <> "so split the command, declare both words on one environment, or give the environment explicitly with $[...]"
  where
    describe w e = "'" <> cwText w <> "' (" <> sourceText e <> ")"
    sourceText e = case ceSource e of
      SrcLiteral _ -> renderEnvCore (ceEnv e)
      SrcBinding (_, n) -> n
      SrcDecl _ _ -> "declared at " <> renderSpan (ceSpan e)
    renderSpan (Span (Position f l _) _) = T.pack f <> ":" <> T.pack (show l)
    renderSpan NoSpan = "its declaration"

    -- A word that selects nothing beside one that does runs in the
    -- environment the other selects, so a misspelling of a declared
    -- word would otherwise go unnoticed until the program is not found
    -- there.
    misspelt tbl ws =
      sequence_
        [ advise WCommandMisspelt (if cwSpan w == NoSpan then sp else cwSpan w) $
            "'" <> cwText w <> "' is not a declared command, so it runs in the environment the command's other words select"
              <> T.concat ["; " <> m | m <- didYouMean ss]
        | w <- ws,
          cwCandidate w,
          not (Map.member (cwText w) tbl),
          let ss = suggest (cwText w) (Map.keys tbl),
          not (null ss)
        ]

    noneMessage ws =
      let seen = [cwText w | w <- ws, cwCandidate w]
          quoted' ns = T.intercalate ", " ["'" <> n <> "'" | n <- ns]
          named = case seen of
            [] -> "no command word could be read"
            [n] -> "'" <> n <> "' is not a declared command"
            ns -> "none of " <> quoted' ns <> " is a declared command"
       in named
            <> "; declare it with `command { \"<name>\" } on <environment>`, "
            <> "import it with `import command { \"<name>\" } from \"<module>\"`, "
            <> "or give the environment explicitly with $[...]"

-- Environment expressions (spec 6.7, 10.2) ---------------------------------------------------

-- | A recipe path written in the module at @modulePath@, as the path
-- relative to the program's base directory @base@ that names the same
-- file. Module paths and the base directory are both relative to where
-- lask runs, or both absolute; where they are not alike, the
-- module-relative path is kept whole, which the base directory joins to
-- unchanged.
--
-- A recipe in a dependency is written as it would be under the default
-- cache, @.lask/deps/...@, wherever @LASK_CACHE_DIR@ puts the cache
-- (@cacheDir@): the path is part of the recipe's lock key and hash, and
-- a lock must not depend on where the machine that wrote it kept its
-- cache. Reading the file maps it back ('resolveInBase').
recipePath :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath
recipePath base cacheDir modulePath written
  | Just canonical <- inCache cacheDir target = canonical
  | isAbsolute base /= isAbsolute target = target
  | otherwise =
      let b = parts base
          t = parts target
          common = length (takeWhile id (zipWith (==) b t))
          rel = replicate (length b - common) ".." <> drop common t
       in if null rel then "." else joinPath rel
  where
    target = collapseDots (normalise (takeDirectory modulePath </> written))
    parts = filter (/= ".") . splitDirectories . collapseDots . normalise

-- | The heads of an environment expression (spec 6.7): the host, a
-- recipe path, or a registry reference. The head is the only place an
-- image is named.
data EnvHead = HeadLocal | HeadRecipe Text | HeadRegistry Text

classifyHead :: Text -> EnvHead
classifyHead h
  | h == "local" = HeadLocal
  | "." `T.isPrefixOf` h = HeadRecipe h
  | otherwise = HeadRegistry h

-- | The run options of the @docker@ profile (spec 10.2, 15.5): how an
-- image runs, never which image it is. They are the keyword parameters
-- of @runnable@, and each takes any expression of its type.
--
-- A container option given null is left out: the one way an argument
-- can say "not given" without giving up a value a caller might mean,
-- such as "" (10.2). A list or a table says it by being empty, and
-- leaves out its null elements and null values the same way.
dockerRunOptions :: [(Text, Type)]
dockerRunOptions =
  [ -- Resource limits.
    ("memory", text),
    ("memory_swap", text),
    ("memory_reservation", text),
    ("cpus", number),
    ("cpu_shares", number),
    ("cpuset_cpus", text),
    ("cpuset_mems", text),
    ("pids_limit", number),
    ("shm_size", text),
    ("blkio_weight", number),
    ("ulimits", list),
    -- Execution context.
    ("workdir", text),
    ("user", text),
    ("env", table),
    ("hostname", text),
    ("init", switch),
    -- Confinement: these narrow the boundary of 10.7.
    ("read_only", switch),
    ("tmpfs", list),
    ("cap_drop", list),
    -- Network.
    ("network", text),
    -- The destinations a container may reach, through a proxy (10.12).
    -- Null as a whole, unlike the other lists: an empty list admits
    -- nothing, so "not given" is null, which a library passes on.
    ("egress", mkUnion list [TyNull]),
    ("dns", list),
    ("dns_search", list),
    ("add_hosts", table),
    ("publish", list),
    -- Host filesystem: where the base directory is mounted and what
    -- the mount permits (10.5), and what is mounted beyond it.
    ("base_mount", text),
    ("base_access", mkUnion TyString [TyMap TyString TyString, TyNull]),
    ("volumes", list)
  ]
  where
    nullable t = mkUnion t [TyNull]
    text = nullable TyString
    number = nullable TyNumber
    switch = nullable TyBool
    list = TyArray (nullable TyString)
    table = TyMap TyString (nullable TyString)

-- | The options that decide which image is used (spec 6.7, 10.2). They
-- are given only in a head's own argument list, as literals, so that
-- the images a program uses are known by reading it.
imageOptionNames :: [Text]
imageOptionNames = ["platform", "context", "inputs", "build_args", "build_network"]

-- | The type of a runnable's options, for a diagnostic that points at
-- the braces.
runOptionNames :: [Text]
runOptionNames = map fst dockerRunOptions

elabEnv :: Ctx -> FilePath -> Locals -> Span -> Text -> Maybe [Arg] -> TC (Core, Type)
elabEnv ctx path locals sp h mArgs = case classifyHead h of
  HeadLocal -> case mArgs of
    Nothing -> pure (Core sp (CEnv "local" []), TyEnvironment)
    Just _ -> envErr "#local takes no argument list"
  HeadRegistry ref -> do
    when (h == "docker" && any positional (maybe [] id mArgs)) $
      () <$ envErr removedDocker
    opts <- options [("platform", TyString)]
    _ <- requireLiteral opts "platform"
    pure (Core sp (CEnv "docker" (("image", Core sp (CStrLit ref)) : opts)), TyEnvironment)
  HeadRecipe written -> do
    dockerfile <- treePath "the recipe path" written
    opts <- options [("platform", TyString), ("context", TyString), ("inputs", TyArray TyString), ("build_args", TyMap TyString TyString), ("build_network", TyString)]
    _ <- requireLiteral opts "platform"
    mapM_ (treePath "'context'") =<< requireLiteral opts "context"
    -- The files of the context the build is given (10.2), relative to it.
    mapM_ (treePath "'inputs'") =<< requireLiteralList opts "inputs"
    requireLiteralTable opts "build_args"
    -- What the build reaches (10.3): "none", or the engine's default.
    network <- requireLiteral opts "build_network"
    case network of
      Just n | n `notElem` ["none", "default"] -> envErr ("'build_network' takes \"none\" or \"default\", not '" <> n <> "'")
      _ -> pure ()
    pure
      ( Core sp (CEnv "docker" (map recipeArg (("dockerfile", Core sp (CStrLit dockerfile)) : opts))),
        TyEnvironment
      )
  where
    envErr :: Text -> TC a
    envErr = abort . diag ETypeEnvConstruct sp

    positional (Arg _ af) = case af of
      APos _ -> True
      AKw _ _ -> False

    options imageOpts = bindEnvOptions ctx path locals imageOpts unknown (maybe [] id mArgs)

    unknown n
      | h == "docker" || n `elem` ["image", "dockerfile"] = removedDocker
      | n `elem` imageOptionNames = "'" <> n <> "' is only valid on a recipe head, #./path/Dockerfile(" <> n <> " = ...)"
      | n `elem` runOptionNames =
          "'" <> n <> "' is a run option: give it in braces, as #" <> h <> "{" <> n <> ": ...}, or to runnable(...)"
      | otherwise = "unknown image option: '" <> n <> "'"

    -- A recipe path is written relative to the directory of the module
    -- that declares it (10.2), and is read — by the runtime, by
    -- `lask sync`, in the lock — relative to the program's base
    -- directory, since the value it ends up in no longer knows its
    -- module. It is rewritten here, where the module is known. A recipe
    -- beside the entry module keeps the path it was written with.
    recipeArg (k, c)
      | k `elem` ["dockerfile", "context"],
        CStrLit p <- coreF c =
          (k, c {coreF = CStrLit (T.pack (recipePath (progBaseDir (ctxProg ctx)) (progCacheDir (ctxProg ctx)) path (T.unpack p)))})
      | otherwise = (k, c)

    -- An image option is read before anything runs, by `lask env
    -- build`, which has no evaluator to compute it with (10.3).
    requireLiteral :: [(Text, Core)] -> Text -> TC (Maybe Text)
    requireLiteral named key = case lookup key named of
      Nothing -> pure Nothing
      Just (Core _ (CStrLit t))
        | T.null t -> envErr ("'" <> key <> "' must not be empty")
        | otherwise -> pure (Just t)
      Just _ -> envErr ("'" <> key <> "' must be a string literal without interpolation")

    requireLiteralList :: [(Text, Core)] -> Text -> TC [Text]
    requireLiteralList named key = case lookup key named of
      Nothing -> pure []
      Just (Core _ (CArray es))
        | Just ts <- mapM literalString es ->
            if any T.null ts then envErr ("'" <> key <> "' must not hold an empty string") else pure ts
      Just _ -> envErr ("'" <> key <> "' must be a list of string literals without interpolation")
      where
        literalString c = case coreF c of
          CStrLit t -> Just t
          _ -> Nothing

    requireLiteralTable :: [(Text, Core)] -> Text -> TC ()
    requireLiteralTable named key = case lookup key named of
      Nothing -> pure ()
      Just (Core _ (CMapLit kvs))
        | all (isLiteralString . snd) kvs -> pure ()
      Just _ -> envErr ("'" <> key <> "' must be a table of string literals without interpolation")
      where
        isLiteralString c = case coreF c of
          CStrLit _ -> True
          _ -> False

    -- A recipe resolves inside the tree of the module it is written in
    -- (10.2), so the module's content hash covers it.
    treePath :: Text -> Text -> TC Text
    treePath what p
      | isAbsolute (T.unpack p) = envErr (what <> " must be a relative path inside the module tree")
      | ".." `elem` splitDirectories (normalise (T.unpack p)) = envErr (what <> " must not escape the module tree")
      | otherwise = pure (T.pack (normalise (T.unpack p)))

-- | A runnable (spec 6.7, 15.5): an environment with run options,
-- from @runnable(env, k = v, ...)@ or its sugar @#head{k: v, ...}@. It
-- takes an 'Environment' only, so options are given once and never
-- applied over a runnable's.
elabRunnable :: Ctx -> FilePath -> Locals -> Span -> Core -> [Arg] -> TC (Core, Type)
elabRunnable ctx path locals sp env args = do
  opts <- bindEnvOptions ctx path locals dockerRunOptions unknown args
  case coreF env of
    CEnv "local" _
      | not (null opts) -> abort (diag ETypeEnvConstruct sp "#local takes no run options")
    _ -> pure ()
  checkBaseOptions opts
  pure (Core sp (CRunnable env opts), TyRunnable)
  where
    -- What the mount of the base directory is given as a literal is
    -- checked here (10.2); anything else, when the command runs.
    checkBaseOptions opts = do
      mount <- case lookup "base_mount" opts of
        Just c@(Core _ (CStrLit t)) -> Just c <$ either (optionErr c) pure (validateBaseMount t)
        Just c | not (isNullLit c) -> pure (Just c)
        _ -> pure Nothing
      case lookup "base_access" opts of
        Just c@(Core _ (CStrLit t)) -> do
          m <- either (optionErr c) pure (parseMode t)
          case mount of
            Just mc
              | m == ModeNone ->
                  optionErr mc "'base_mount' is given with base_access \"none\", which mounts nothing"
            _ -> pure ()
        Just c@(Core _ (CMapLit kvs))
          | Just pairs <- mapM literalValue kvs -> () <$ either (optionErr c) pure (accessTable pairs)
        _ -> pure ()
      -- An entry of egress written as a literal, and egress with
      -- network or publish, both written as literals (10.12). A
      -- library passes its own parameters on, null when not given, and
      -- is held to it when the command runs.
      case lookup "egress" opts of
        Just (Core _ (CArray es)) -> do
          mapM_ (\e -> case coreF e of CStrLit t -> () <$ either (optionErr e) pure (parseEgressEntry t); _ -> pure ()) es
          case [(k, o) | k <- ["network", "publish"], Just o <- [lookup k opts], givenLiteral o] of
            (k, o) : _ -> optionErr o ("'" <> k <> "' is given with egress, which provides the network: a container given egress reaches only what it lists, and publishes no port")
            [] -> pure ()
        _ -> pure ()

    literalValue (k, v) = case coreF v of
      CStrLit t -> Just (k, t)
      _ -> Nothing

    isNullLit c = case coreF c of
      CNull -> True
      _ -> False

    -- A literal that gives the option: not null, and not a list of
    -- nothing but nulls, which leaves it out (10.2).
    givenLiteral c = case coreF c of
      CStrLit _ -> True
      CArray xs -> any (not . isNullLit) xs
      _ -> False

    optionErr :: Core -> Text -> TC a
    optionErr c = abort . diag ETypeEnvConstruct (coreSpan c)

    unknown n
      | n `elem` ["image", "dockerfile"] = "a runnable cannot change the image; name it by the head, as #alpine:3.20"
      | n `elem` imageOptionNames =
          "'" <> n <> "' decides the image, and is given on the head, as #alpine:3.20(" <> n <> " = ...)"
      | otherwise = "unknown run option: '" <> n <> "'"

-- | An option an environment expression or a runnable does not take,
-- with the image and run options close to it when it is none of them.
-- One that is an option, given in the wrong place, is explained by the
-- message instead.
unknownEnvOption :: Text -> Diagnostic -> Diagnostic
unknownEnvOption n
  | n `elem` known || n `elem` ["image", "dockerfile"] = id
  | otherwise = suggesting n known
  where
    known = imageOptionNames <> runOptionNames

-- | Migration hint for the removed @#docker(...)@ form.
removedDocker :: Text
removedDocker =
  "#docker(...) was removed: name the image by the head, as #alpine:3.20(memory = \"4g\"), "
    <> "or a recipe by its path, as #./images/build/Dockerfile(context = \".\")"

-- | Bind the named arguments of an environment expression or an option
-- application against the options it accepts (spec 6.7, 7.5).
bindEnvOptions :: Ctx -> FilePath -> Locals -> [(Text, Type)] -> (Text -> Text) -> [Arg] -> TC [(Text, Core)]
bindEnvOptions ctx path locals sig unknown = foldM step []
  where
    step acc (Arg asp af) = case af of
      APos _ ->
        abort . diag ETypeEnvConstruct asp $
          "environment options are named, as memory = \"4g\"; the image is named by the head, as #alpine:3.20"
      AKw n e -> do
        when (n `elem` map fst acc) $
          () <$ abort (diag ETypeEnvConstruct asp ("duplicate environment option: '" <> n <> "'"))
        case lookup n sig of
          Just ty -> do
            c <- checkEnvArg e ty
            pure (acc <> [(n, c)])
          Nothing -> abort (unknownEnvOption n (diag ETypeEnvConstruct asp (unknown n)))

    -- A list or table option is declared with nullable elements, so
    -- that a literal can hold a null to leave out (10.2). A value
    -- already typed as a list or table of strings conforms to that as
    -- it is, containers being covariant (4.4).
    checkEnvArg e ty = check ctx path locals e ty
