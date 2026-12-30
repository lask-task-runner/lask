{-# LANGUAGE OverloadedStrings #-}

-- | Shell completion (spec 11.7): the candidate model behind the
-- hidden @lask __complete@ protocol, and the scripts that
-- @lask completion@ prints.
--
-- Two rules shape everything here.
--
-- The first is the boundary rule of spec 11.2: every token after the
-- function name of @run@ \/ @eval@ is an argument of that function, so
-- past that point @lask@'s own options leave the candidate set and the
-- function's keyword parameters take their place.
--
-- The second is that completion runs on every keystroke, against
-- whatever module happens to be in the working directory. It
-- therefore only ever /parses/ the entry module: no elaboration, no
-- import resolution, no dependency cache, no network, and above all
-- no evaluation — a default value is read as the source text that
-- produced it, never run (spec 11.6).
module Command.Lask.Complete
  ( -- * Protocol
    Candidate (..),
    Response (..),
    renderResponse,
    dirError,
    dirNoSpace,
    dirNoFileComp,
    dirKeepOrder,
    activeHelpMarker,

    -- * Answering a request
    Resolver (..),
    fileResolver,
    complete,
    runComplete,

    -- * Where a request is, in the CLI grammar
    Plan (..),
    Opt (..),
    ValueSpec (..),
    PathKind (..),
    classify,
    classifyWith,

    -- * The completion index
    CompleteIndex (..),
    IndexDecl (..),
    IndexParam (..),
    ParamValues (..),
    buildIndex,

    -- * Scripts
    Shell (..),
    parseShell,
    shellName,
    completionScript,
  )
where

import Command.Lask.Help (ParamKind (..), declParams, isFunctionDecl)
import Command.Lask.Locate (defaultEntry, locateEntry)
import Control.Exception (IOException, SomeException, try)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum)
import Data.List (isPrefixOf, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Language.Lask.Deps.File (DepsFile (..), defaultDepsFileName, parseDepsFile)
import Language.Lask.Doc (DocComment (..), docBlockAbove, emptyDoc, parseDoc)
import Language.Lask.Lexer (lexTokensWithComments)
import Language.Lask.Lexer.Token (Spanned (..))
import Language.Lask.Span (Position (..), Span (..), spanText)
import qualified Language.Lask.Syntax.AST as AST
import Language.Lask.Syntax.Parser (parseModule)
import Language.Lask.Utils (kebabToSnake, namespacesOf, readSourceFile, snakeToKebab)
import System.Directory (doesDirectoryExist, getFileSize, listDirectory)
import System.FilePath (normalise, takeDirectory, takeExtension, (</>))
import System.IO (hSetEncoding, stdout, utf8)
import System.Timeout (timeout)
import Language.Lask.Types (refinementKeyword)

-- Protocol ---------------------------------------------------------------------

-- | One candidate. The description is rendered by the shells that
-- have somewhere to put it (zsh, fish) and dropped by bash.
data Candidate = Candidate
  { candValue :: Text,
    candDesc :: Maybe Text
  }
  deriving (Show, Eq)

data Response = Response
  { resCandidates :: [Candidate],
    resDirective :: Int
  }
  deriving (Show, Eq)

-- | Ignore the candidates; let the shell fall back to its default.
dirError :: Int
dirError = 1

-- | Do not append a space (a directory prefix, a @--opt=@ fragment).
dirNoSpace :: Int
dirNoSpace = 2

-- | Do not fall back to file completion when the list is empty.
dirNoFileComp :: Int
dirNoFileComp = 4

-- | Emit in the given order instead of sorting.
dirKeepOrder :: Int
dirKeepOrder = 8

-- | Lines carrying a message rather than a candidate (spec 11.7).
activeHelpMarker :: Text
activeHelpMarker = "_lask_help"

-- | @value[\\tdescription]@ lines, then the directive line.
--
-- Values and descriptions are repository content that ends up inside
-- a shell's completion machinery, so everything that could break the
-- line protocol is removed here, once, for all three shells.
renderResponse :: Response -> Text
renderResponse (Response cands directive) =
  T.unlines (map row cands <> [":" <> T.pack (show directive)])
  where
    row (Candidate v Nothing) = clean v
    row (Candidate v (Just d)) = clean v <> "\t" <> ellipsis (clean d)

    clean = T.filter (\c -> c >= ' ' && c /= '\DEL')

    ellipsis d
      | T.length d <= 60 = d
      | otherwise = T.stripEnd (T.dropWhileEnd (/= ' ') (T.take 61 d)) <> "..."

-- Resolving --------------------------------------------------------------------

-- | The filesystem, as completion needs it. A record rather than
-- direct 'IO' so that the grammar and the index can be tested against
-- an in-memory project.
data Resolver = Resolver
  { -- | 'Nothing' for anything unreadable, or larger than the cap.
    resolveRead :: FilePath -> IO (Maybe Text),
    -- | Directory entries as @(name, isDirectory)@; @[]@ when the
    -- directory cannot be listed.
    resolveList :: FilePath -> IO [(FilePath, Bool)],
    -- | The entry module when the line gives no @--module@: @main.lask@
    -- here or in the nearest directory above (spec 11.1).
    resolveEntry :: IO FilePath
  }

-- | Modules above this are not read; completion falls back to the
-- static grammar (spec 11.7).
maxModuleBytes :: Integer
maxModuleBytes = 4 * 1024 * 1024

fileResolver :: Resolver
fileResolver =
  Resolver
    { resolveRead = \path -> do
        sz <- try' (getFileSize path)
        case sz of
          Right n
            | n <= maxModuleBytes ->
                either (const Nothing) Just <$> try' (readSourceFile path)
          _ -> pure Nothing,
      resolveList = \dir -> do
        entries <- try' (listDirectory dir)
        case entries of
          Left _ -> pure []
          Right names -> mapM (withKind dir) names,
      resolveEntry = locateEntry
    }
  where
    withKind dir n = do
      isDir <- try' (doesDirectoryExist (dir </> n))
      pure (n, either (const False) id isDir)

    try' :: IO a -> IO (Either IOException a)
    try' = try

-- | Answer one request. Never throws: an unreadable module or a
-- missing directory costs candidates, not the response.
complete :: Resolver -> [Text] -> IO Response
complete r ws = do
  -- Whether a word after a keyword parameter is its value depends on
  -- the parameter's type (spec 11.2), so a line inside a function's
  -- arguments is walked again with the module's flags.
  -- Which words after a namespace continue the function path depends
  -- on the namespaces the module publishes (spec 11.2), so a line with
  -- a function word is walked again with them too.
  entry <- resolveEntry r
  let st0 = walkSt (initialSt entry) (if null ws then [] else init ws)
  plan <-
    if stSawFn st0
      then do
        idx <- loadIndex r (stModule st0)
        pure (classifyIn entry (isFlagParam idx) (`Set.member` indexNamespaces idx) ws)
      else pure (classifyFrom entry (\_ _ -> False) ws)
  answer r plan

-- | A keyword parameter written alone to bind @true@ (spec 11.2).
isFlagParam :: CompleteIndex -> Text -> Text -> Bool
isFlagParam idx fn param = maybe False ipFlag (paramOf idx fn param)

answer :: Resolver -> Plan -> IO Response
answer r plan = case plan of
  PCommands cmds pfx ->
    pure (noFiles [Candidate n (Just d) | (n, d) <- cmds, matches pfx n])
  POptions opts used pfx ->
    pure (noFiles (optionCandidates opts used pfx))
  POptValue spec pfx emit ->
    prefixed emit <$> valueCandidates r spec pfx
  PShellName pfx ->
    pure
      ( noFiles
          [ Candidate (shellName s) (Just (shellDesc s))
          | s <- [Bash, Zsh, Fish],
            matches pfx (shellName s)
          ]
      )
  PCommandWord modPath pfx -> do
    idx <- loadIndex r modPath
    pure
      ( noFiles
          [ Candidate w env
          | (w, env) <- ciCommands idx,
            -- Spec 11.8: a command word is a program name, matched by
            -- exact text. The kebab mapping of 11.2 must not apply, or
            -- `docker-compose` would resolve to `docker_compose`.
            pfx `T.isPrefixOf` w
          ]
      )
  PDepName modPath pfx -> do
    names <- depNames r modPath
    pure (noFiles [Candidate n Nothing | n <- names, matches pfx n])
  PFunctionName modPath ns pfx -> do
    idx <- loadIndex r modPath
    pure (noFiles (functionCandidates idx ns pfx))
  PFnFlags modPath fn used pfx -> do
    idx <- loadIndex r modPath
    pure (noFiles (flagCandidates idx fn used pfx))
  PFnValue modPath fn param pfx emit -> do
    idx <- loadIndex r modPath
    case paramOf idx fn param of
      Nothing -> pure (Response [] dirNoFileComp)
      Just p -> prefixed emit <$> valueCandidates r (paramSpec idx (ipValues p)) pfx
  PFnArg modPath fn n -> do
    idx <- loadIndex r modPath
    pure (Response (map hint (positionalHint idx fn n)) 0)
  PFree -> pure (Response [] dirNoFileComp)
  PNothing -> pure (Response [] 0)
  where
    noFiles cs = Response cs dirNoFileComp
    hint t = Candidate activeHelpMarker (Just t)

    -- The @--opt=value@ form completes the whole word, so that zsh and
    -- fish replace it correctly; bash, which splits the word at the
    -- @=@ itself, trims the prefix back off in its script.
    prefixed emit resp
      | T.null emit = resp
      | otherwise =
          resp
            { resCandidates =
                [c {candValue = emit <> candValue c} | c <- resCandidates resp]
            }

-- | The @__complete@ entry point: render the response for @words@ on
-- stdout and exit successfully, whatever happened (spec 11.7).
runComplete :: [String] -> IO ()
runComplete args = do
  hSetEncoding stdout utf8
  r <- try (timeout budgetMicros (render (map T.pack args)))
  TIO.putStr $ case r of
    Right (Just out) -> out
    Right Nothing -> giveUp
    Left e -> const giveUp (e :: SomeException)
  where
    budgetMicros = 200000
    giveUp = renderResponse (Response [] dirError)
    render ws = do
      resp <- complete fileResolver ws
      let out = renderResponse resp
      -- Forced inside the budget: a slow parse must not escape it by
      -- being deferred to the write.
      T.length out `seq` pure out

-- Candidates -------------------------------------------------------------------

optionCandidates :: [Opt] -> [Text] -> Text -> [Candidate]
optionCandidates opts used pfx =
  [ Candidate ("--" <> optLong o) (Just (optHelp o))
  | o <- opts,
    offerable o,
    matches pfx ("--" <> optLong o)
  ]
    <> [ Candidate (T.pack ['-', c]) (Just (optHelp o))
       | o <- opts,
         offerable o,
         Just c <- [optShort o],
         matches pfx (T.pack ['-', c])
       ]
  where
    offerable o =
      optLong o `notElem` used
        && all (`elem` used) (optNeeds o)
        && not (any (`elem` used) (optBlocks o))

-- | Function names (spec 11.2), less everything that could not be
-- called: plain values, @\@hidden@ and @internal@ declarations, and
-- functions taking a positional @Environment@ — no decoding mode can
-- construct one, so offering them would complete into a pre-execution
-- error.
--
-- @ns@ is the namespace the words before have named, with its @.@, or
-- empty. A name in a namespace is offered as its next word, @db@ and
-- then @migrate@ (spec 11.2), unless the word being typed already has
-- a @.@, which asks for the qualified name in one word.
functionCandidates :: CompleteIndex -> Text -> Text -> [Candidate]
functionCandidates idx ns pfx =
  nubOn
    candValue
    [ if dotted || not (isGroup rest)
        then Candidate (renderName pfx shown) (idSummary d)
        else Candidate (renderName pfx (T.takeWhile (/= '.') rest)) Nothing
    | d <- ciDecls idx,
      idCallable d,
      not (idHidden d),
      not (idInternal d),
      idCliCallable d,
      Just rest <- [T.stripPrefix ns (idName d)],
      let shown = if dotted then rest else T.takeWhile (/= '.') rest,
      matches pfx shown
    ]
  where
    dotted = "." `T.isInfixOf` pfx
    isGroup = T.isInfixOf "."
    nubOn f = go Set.empty
      where
        go _ [] = []
        go seen (c : cs)
          | f c `Set.member` seen = go seen cs
          | otherwise = c : go (Set.insert (f c) seen) cs

-- | The namespaces the indexed names go through (spec 5, \"Namespace
-- re-export\").
indexNamespaces :: CompleteIndex -> Set.Set Text
indexNamespaces = namespacesOf . map idName . ciDecls

-- | The keyword parameters of one function, plus the @--help@ that
-- spec 11.2 intercepts after the function name. @-h@ is deliberately
-- absent there: it is not intercepted, because it would collide with
-- the short form of a single-character keyword parameter.
flagCandidates :: CompleteIndex -> Text -> [Text] -> Text -> [Candidate]
flagCandidates idx fn used pfx =
  [ Candidate (renderName pfx ("--" <> ipName p)) (ipDoc p)
  | p <- keywords,
    -- @--help@ written alone shows the help, and never binds a
    -- parameter named help (spec 11.2, 11.6): only the @--help@
    -- below is offered.
    ipName p /= "help",
    matches pfx ("--" <> ipName p)
  ]
    <> [ Candidate (T.cons '-' (ipName p)) (ipDoc p)
       | p <- keywords,
         T.length (ipName p) == 1,
         matches pfx (T.cons '-' (ipName p))
       ]
    <> [ Candidate "--help" (Just "Show this function's help")
       | "help" `notElem` used,
         matches pfx "--help"
       ]
  where
    keywords =
      [ p
      | p <- maybe [] idParams (declOf idx fn),
        ipKind p == ParamKeyword,
        -- Spec 11.2: an Environment keyword parameter keeps its
        -- default and cannot be supplied from the CLI.
        not (ipEnvironment p),
        -- Duplicate binding is a pre-execution error, so a parameter
        -- already given is not offered again.
        ipName p `notElem` used
      ]

valueCandidates :: Resolver -> ValueSpec -> Text -> IO Response
valueCandidates r spec pfx = case spec of
  VChoices cs ->
    pure (Response [Candidate v d | (v, d) <- cs, matches pfx v] dirNoFileComp)
  VOpaque -> pure (Response [] dirNoFileComp)
  VShellFile -> pure (Response [] 0)
  VPath kind -> pathCandidates r kind pfx

-- | Paths are enumerated here rather than delegated to a
-- shell-specific directive, so that the @*.lask@ filter behaves
-- identically in all three shells.
pathCandidates :: Resolver -> PathKind -> Text -> IO Response
pathCandidates r kind pfx = do
  entries <- resolveList r listDir
  let cands =
        [ Candidate (T.pack (dirPart <> name <> (if isDir then "/" else ""))) Nothing
        | (name, isDir) <- sortOn fst entries,
          base `isPrefixOf` name,
          -- A dotfile is offered only once the dot is typed.
          "." `isPrefixOf` base || not ("." `isPrefixOf` name),
          wanted isDir name
        ]
      allDirs = not (null cands) && all (T.isSuffixOf "/" . candValue) cands
  pure (Response cands (dirNoFileComp + (if allDirs then dirNoSpace else 0)))
  where
    typed = T.unpack pfx
    -- @dirPart@ keeps its trailing slash, because it is put back in
    -- front of every candidate; the directory to list does not.
    (dirPart, base) =
      let (revBase, revDir) = break (== '/') (reverse typed)
       in (reverse revDir, reverse revBase)
    listDir = case dirPart of
      "" -> "."
      "/" -> "/"
      d -> init d
    wanted isDir name = case kind of
      PathAny -> True
      PathDir -> isDir
      PathSuffix ext -> isDir || T.pack (takeExtension name) == ext

-- | The message shown while a positional argument is being typed: the
-- one place where completion says what to type rather than typing it.
positionalHint :: CompleteIndex -> Text -> Int -> [Text]
positionalHint idx fn n = case declOf idx fn of
  Nothing -> []
  Just d ->
    case drop n [p | p <- idParams d, ipKind p == ParamPositional] of
      (p : _) -> [describe p]
      [] -> map describe [p | p <- idParams d, ipKind p == ParamVariadic]
  where
    describe p =
      ipName p
        <> maybe "" (" : " <>) (ipTypeText p)
        <> maybe "" (" - " <>) (ipDoc p)

-- | Prefix matching under the @kebab -> snake@ mapping of spec 11.2,
-- so that @show-@ matches @show_version@.
matches :: Text -> Text -> Bool
matches pfx name = kebabToSnake pfx `T.isPrefixOf` kebabToSnake name

-- | Render a candidate in the kebab-case the command line is written
-- in (spec 11.2, 11.6). A prefix already typed with @_@ keeps the name
-- as declared, since a shell drops a candidate that does not start
-- with what was typed.
renderName :: Text -> Text -> Text
renderName pfx name
  | "_" `T.isInfixOf` pfx = name
  | otherwise = snakeToKebab name

declOf :: CompleteIndex -> Text -> Maybe IndexDecl
declOf idx fn = lookup (kebabToSnake fn) [(idName d, d) | d <- ciDecls idx]

paramOf :: CompleteIndex -> Text -> Text -> Maybe IndexParam
paramOf idx fn param = do
  d <- declOf idx fn
  lookup (kebabToSnake param) [(ipName p, p) | p <- idParams d]

-- | @\@complete \<param\> \@keys \<binding\>@ is resolved here: by
-- reading the keys written in the map literal, never by evaluating
-- the binding (spec 3.1).
paramSpec :: CompleteIndex -> ParamValues -> ValueSpec
paramSpec idx pv = case pv of
  PvSpec spec -> spec
  PvKeys binding -> case Map.lookup binding (ciMapKeys idx) of
    Just keys | not (null keys) -> VChoices [(k, Nothing) | k <- keys]
    _ -> VOpaque

depNames :: Resolver -> FilePath -> IO [Text]
depNames r modPath = do
  txt <- resolveRead r (inModuleDir modPath defaultDepsFileName)
  pure $ case txt of
    Nothing -> []
    Just t -> case parseDepsFile (BL.fromStrict (TE.encodeUtf8 t)) of
      Left _ -> []
      Right df -> Map.keys (depsEntries df)

-- | A sibling of the entry module. A bare module name yields a bare
-- name, rather than @takeDirectory@'s @\".\/\"@ prefix.
inModuleDir :: FilePath -> FilePath -> FilePath
inModuleDir modPath name = case break (== '/') (reverse modPath) of
  (_, []) -> name
  (_, _ : revDir) -> reverse revDir </> name

-- The grammar ------------------------------------------------------------------

-- | What a request position asks for. Keeping this separate from the
-- filesystem is what makes the boundary rule testable.
data Plan
  = -- | Subcommand names with their descriptions.
    PCommands [(Text, Text)] Text
  | -- | Options, the long names already used, and the typed prefix.
    POptions [Opt] [Text] Text
  | -- | The value of an option: what to offer, the typed prefix, and
    -- the text to put back in front of each candidate (@--opt=@ for
    -- the inline form, empty otherwise).
    POptValue ValueSpec Text Text
  | -- | A function name, in the namespace given (with its @.@, or
    -- empty) when the words before named one.
    PFunctionName FilePath Text Text
  | PFnFlags FilePath Text [Text] Text
  | PFnValue FilePath Text Text Text Text
  | -- | The nth positional argument of a function is being typed.
    PFnArg FilePath Text Int
  | -- | A command word declared by the module (spec 11.8).
    PCommandWord FilePath Text
  | PDepName FilePath Text
  | PShellName Text
  | -- | A name the user invents (@deps add NAME@).
    PFree
  | PNothing
  deriving (Show, Eq)

data ValueSpec
  = VChoices [(Text, Maybe Text)]
  | VPath PathKind
  | -- | A value the CLI cannot enumerate (an id, a URL): offer
    -- nothing, and do not let the shell offer files either.
    VOpaque
  | -- | Leave it to the shell's own file completion.
    VShellFile
  deriving (Show, Eq)

data PathKind
  = -- | Files and directories alike.
    PathAny
  | -- | Directories only.
    PathDir
  | -- | Directories, and files with this extension.
    PathSuffix Text
  deriving (Show, Eq)

data Opt = Opt
  { optLong :: Text,
    optShort :: Maybe Char,
    optValue :: Maybe ValueSpec,
    optHelp :: Text,
    -- | Offered only once these long options are present.
    optNeeds :: [Text],
    -- | Not offered once any of these is present.
    optBlocks :: [Text]
  }
  deriving (Show, Eq)

data PosSpec = PosFunction | PosCommandWord | PosDepName | PosShell | PosFree | PosPath PathKind
  deriving (Show, Eq)

-- | What a subcommand does with the tokens after its positional.
data Boundary
  = -- | Ordinary parsing continues (@envs list@).
    NoBoundary
  | -- | They are the function's arguments (spec 11.2): lask's options
    -- give way to the function's keyword parameters.
    FunctionArgs
  | -- | They belong to a program lask only launches (spec 11.8):
    -- nothing is intercepted, so nothing is completed either.
    ProgramArgs
  deriving (Show, Eq)

data Cmd = Cmd
  { cmdName :: Text,
    cmdHelp :: Text,
    cmdSubs :: [Cmd],
    cmdOpts :: [Opt],
    cmdPos :: [PosSpec],
    cmdBoundary :: Boundary
  }

switchOpt :: Text -> Text -> Opt
switchOpt l h = Opt l Nothing Nothing h [] []

valueOpt :: Text -> ValueSpec -> Text -> Opt
valueOpt l v h = Opt l Nothing (Just v) h [] []

helpOpt :: Opt
helpOpt = Opt "help" (Just 'h') Nothing "Show this help text" [] []

commonOpts :: [Opt]
commonOpts =
  [ valueOpt "module" (VPath (PathSuffix ".lask")) "Path to the entry module",
    valueOpt
      "output"
      (VChoices [("text", Just "Human-readable"), ("json", Just "Machine-readable"), ("pretty-json", Just "Formatted JSON")])
      "What stdout is written in: the result of eval, or the report of a command",
    valueOpt
      "log-format"
      (VChoices [("text", Just "Human-readable"), ("json", Just "JSON Lines")])
      "What stderr is written in: logs and diagnostics",
    valueOpt "trace-id" VOpaque "Trace identifier for this execution",
    switchOpt "no-color" "Disable colored output"
  ]

-- | The options of the commands that evaluate (spec 12.9).
obsOpts :: [Opt]
obsOpts =
  [ switchOpt "summary" "End with a summary of the run and its commands on stderr",
    valueOpt "otlp-endpoint" VOpaque "Send the trace of the run to this OTLP/HTTP endpoint"
  ]

plain :: Text -> Text -> [Opt] -> Cmd
plain n h opts = Cmd n h [] (opts <> [helpOpt]) [] NoBoundary

-- | The CLI surface of spec 11.1, as data. It mirrors
-- "Command.Lask.Options"; the end-to-end tests compare the two so
-- that they cannot drift apart unnoticed.
rootCommands :: [Cmd]
rootCommands =
  [ -- Run tasks.
    runLike "run" "Run a function (its result is not printed)",
    runLike "eval" "Run a function and print its result",
    (plain "cmd" "Run a declared command in its declared environment" (commonOpts <> obsOpts))
      { cmdPos = [PosCommandWord],
        -- Spec 11.8: every token after the command word reaches the
        -- program verbatim, @--help@ included.
        cmdBoundary = ProgramArgs
      },
    plain "repl" "Start an interactive session" commonOpts,
    -- Set up the project.
    ( plain
        "sync"
        "Fetch dependencies, pull and build images (with FUNCTION, only those it uses), and write the lock file"
        ( commonOpts
            <> [ switchOpt "frozen" "Fail instead of updating lask.json or the lock file",
                 switchOpt "prune" "Remove the dependencies no .lask file of the project imports"
               ]
        )
    )
      { cmdPos = [PosFunction]
      },
    Cmd "deps" "List, graph, add and remove dependencies" depsSubs [helpOpt] [] NoBoundary,
    Cmd "envs" "List environments, their images, and whether each is present" envsSubs [helpOpt] [] NoBoundary,
    Cmd "secrets" "List and check secret references" secretsSubs [helpOpt] [] NoBoundary,
    -- Develop.
    plain "check" "Statically validate the module" commonOpts,
    (plain "fmt" "Format the project's .lask files" (commonOpts <> fmtOpts))
      { -- Any number of files and directories.
        cmdPos = repeat (PosPath (PathSuffix ".lask"))
      },
    Cmd "lsp" "Start the language server editors talk to" lspSubs [helpOpt] [] NoBoundary,
    Cmd "otel" "Start and stop a local trace viewer for runs" otelSubs [helpOpt] [] NoBoundary,
    (plain "completion" "Print the shell completion script" []) {cmdPos = [PosShell]},
    plain "version" "Print the lask version" []
  ]
  where
    runLike n h =
      Cmd
        { cmdName = n,
          cmdHelp = h,
          cmdSubs = [],
          cmdOpts = commonOpts <> obsOpts <> runOpts,
          cmdPos = [PosFunction],
          cmdBoundary = FunctionArgs
        }

    runOpts =
      [ valueOpt
          "arg-decode"
          ( VChoices
              [ ("text", Just "Every argument is a String"),
                ("json", Just "Every argument is JSON"),
                ("auto", Just "JSON when it parses, else String")
              ]
          )
          "How to decode function arguments",
        Opt "help" (Just 'h') Nothing "Show the help of FUNCTION, or list the module's functions" [] [],
        switchOpt "confirm" "Approve the confirmation lask.json asks for"
      ]

    fmtOpts =
      [ switchOpt "check" "List the files that are not formatted, and change none",
        switchOpt "stdin" "Format standard input to standard output"
      ]

    depsSubs =
      [ plain "list" "List the dependencies, what lask.json requests and the lock pins, and whether each is in use" commonOpts,
        (plain "graph" "Show the dependency graph the lock records" (commonOpts <> [valueOpt "depth" VOpaque "Show N levels of dependencies"]))
          { cmdPos = [PosDepName]
          },
        (plain "add" "Fetch a source, record it with its content hash, and cache it" (commonOpts <> addSource))
          { cmdPos = [PosFree]
          },
        (plain "rm" "Remove a dependency no module imports, with what only it needed" commonOpts)
          { cmdPos = [PosDepName]
          }
      ]

    addSource =
      [ (valueOpt "git" VOpaque "Git repository URL") {optBlocks = ["url"]},
        (valueOpt "rev" VOpaque "Tag or commit") {optNeeds = ["git"]},
        (valueOpt "url" VOpaque "Archive or single .lask file URL") {optBlocks = ["git", "rev"]}
      ]

    secretsSubs =
      [ (plain "list" "List the secret references in the environment, without reaching any store" commonOpts)
          { cmdPos = [PosFunction]
          },
        ( plain
            "check"
            "Check that each store can be reached, logged in to and read from"
            (commonOpts <> [switchOpt "read" "Also read each value (issues a dynamic secret, then revokes it)"])
        )
          { cmdPos = [PosFunction]
          }
      ]

    lspSubs =
      [plain "serve" "Start the language server, on stdin and stdout" []]

    otelSubs =
      [ plain
          "serve"
          "Run a local trace viewer (Grafana) to send the traces of runs to"
          [ Opt "detach" (Just 'd') Nothing "Leave the viewer running in the background once it is up" [] [],
            valueOpt "ui-port" VOpaque "Host port of Grafana",
            valueOpt "otlp-port" VOpaque "Host port of the OTLP/HTTP endpoint"
          ],
        plain "stop" "Stop the trace viewer and remove it" []
      ]

    envsSubs =
      [ (plain "list" "List the environments, what the lock resolves them to, what requires them, and whether each image is on the container engine" commonOpts)
          { cmdPos = [PosFunction]
          },
        (plain "commands" "List the programs tasks run in each environment" (commonOpts <> [switchOpt "verbose" "List each command, where it is written, in place of its programs"]))
          { cmdPos = [PosFunction]
          },
        (plain "files" "List the host files each environment's commands may reach" (commonOpts <> [switchOpt "verbose" "Also list the files read and written by path"]))
          { cmdPos = [PosFunction]
          },
        (plain "network" "List the networks each environment's commands may reach" commonOpts)
          { cmdPos = [PosFunction]
          },
        (plain "access" "List the host files and networks each environment's commands may reach" commonOpts)
          { cmdPos = [PosFunction]
          },
        (plain "secrets" "List the secrets each environment's commands are given, and how" commonOpts)
          { cmdPos = [PosFunction]
          }
      ]

-- | The walk state: what the words consumed so far have established.
data St = St
  { stCmds :: [Cmd],
    stCmd :: Maybe Cmd,
    stOpts :: [Opt],
    stUsed :: [Text],
    stModule :: FilePath,
    stPos :: Int,
    -- | An option whose value is the word under the cursor.
    stPending :: Maybe ValueSpec,
    -- | The function name of @run@ \/ @eval@, once consumed.
    stFn :: Maybe Text,
    stFnUsed :: [Text],
    stFnPos :: Int,
    -- | A keyword parameter whose value is the word under the cursor.
    stPendingFn :: Maybe Text,
    stAfterSep :: Bool,
    -- | Everything from here on belongs to a program lask only
    -- launches (spec 11.8).
    stOpaque :: Bool,
    -- | Whether a keyword parameter of a function is a flag.
    stIsFlag :: Text -> Text -> Bool,
    -- | Whether a name, as declared, is a namespace the module
    -- publishes, after which the function path goes on (spec 11.2).
    stIsNs :: Text -> Bool,
    -- | The namespace the function path has named so far, with its
    -- @.@, or empty.
    stNs :: Text,
    -- | Whether a word of the function path was consumed: the module
    -- then decides how the rest of the line is read.
    stSawFn :: Bool,
    -- | 'stPendingFn' is a flag, whose value the next word is only
    -- when it is @true@ or @false@; it is still offered those two.
    stAfterFlag :: Bool
  }

-- | Where the request is, in the grammar above.
--
-- @ws@ are the words after the program name; the last one is the word
-- under the cursor, and may be empty.
classify :: [Text] -> Plan
classify = classifyWith (\_ _ -> False)

-- | 'classify', knowing which keyword parameters of a function are
-- flags.
classifyWith :: (Text -> Text -> Bool) -> [Text] -> Plan
classifyWith = classifyFrom defaultEntry

-- | 'classifyWith', with the entry module a line that gives no
-- @--module@ names.
classifyFrom :: FilePath -> (Text -> Text -> Bool) -> [Text] -> Plan
classifyFrom entry isFlag = classifyIn entry isFlag (const False)

-- | 'classifyFrom', knowing the namespaces of the module as well.
classifyIn :: FilePath -> (Text -> Text -> Bool) -> (Text -> Bool) -> [Text] -> Plan
classifyIn entry isFlag isNs [] = atCursor (initialSt entry) {stIsFlag = isFlag, stIsNs = isNs} ""
classifyIn entry isFlag isNs ws = walk (initialSt entry) {stIsFlag = isFlag, stIsNs = isNs} (init ws) (last ws)

initialSt :: FilePath -> St
initialSt entry =
  St
    { stCmds = rootCommands,
      stCmd = Nothing,
      stOpts = [helpOpt],
      stUsed = [],
      stModule = entry,
      stPos = 0,
      stPending = Nothing,
      stFn = Nothing,
      stFnUsed = [],
      stFnPos = 0,
      stPendingFn = Nothing,
      stAfterSep = False,
      stOpaque = False,
      stIsFlag = \_ _ -> False,
      stIsNs = const False,
      stNs = "",
      stSawFn = False,
      stAfterFlag = False
    }

cmdSummary :: Cmd -> (Text, Text)
cmdSummary c = (cmdName c, cmdHelp c)

walk :: St -> [Text] -> Text -> Plan
walk st ws = atCursor (walkSt st ws)

-- | The state the completed words leave.
walkSt :: St -> [Text] -> St
walkSt st [] = st
walkSt st (_ : rest) | stOpaque st = walkSt st rest
walkSt st (w : rest) = case stFn st of
  Just _ -> walkSt (inFunctionArgs st w) rest
  Nothing -> case optWord w of
    Just (name, inline) -> optionWord st name inline rest
    Nothing -> case matchCommand st w of
      Just st' -> walkSt st' rest
      Nothing -> walkSt (consumePositional st w) rest

-- | Past the function name, spec 11.2 applies: a bare @--@ ends the
-- @--help@ scan, and everything else is the function's own argument.
--
-- 'stPendingFn' does double duty: it remembers the keyword parameter
-- whose value comes next, so that the value is not miscounted as a
-- positional argument, and — when the line ends there — it says that
-- the word being typed /is/ that value.
inFunctionArgs :: St -> Text -> St
inFunctionArgs st w
  | w == "--" = st {stAfterSep = True, stPendingFn = Nothing, stAfterFlag = False}
  | stAfterSep st = positional
  | otherwise = case optWord w of
      Nothing
        | stAfterFlag st, w `notElem` ["true", "false"] -> positional
        | Just _ <- stPendingFn st -> st {stPendingFn = Nothing, stAfterFlag = False}
        | otherwise -> positional
      Just (name, Just _) -> keyword name Nothing
      Just (name, Nothing) ->
        (keyword name (Just (kebabToSnake name))) {stAfterFlag = isFlag name}
  where
    positional = st {stFnPos = stFnPos st + 1, stPendingFn = Nothing, stAfterFlag = False}
    keyword name pending =
      st {stFnUsed = kebabToSnake name : stFnUsed st, stPendingFn = pending, stAfterFlag = False}
    isFlag name = maybe False (\fn -> stIsFlag st fn (kebabToSnake name)) (stFn st)

optionWord :: St -> Text -> Maybe Text -> [Text] -> St
optionWord st name inline rest = case (inline, optValue =<< lookupOpt (stOpts st) name) of
  (Just v, _) -> walkSt (record name v used) rest
  (Nothing, Just spec) -> case rest of
    -- The value is the next word, or — when there is none — the word
    -- being typed.
    (v : more) -> walkSt (record name v used) more
    [] -> walkSt used {stPending = Just spec} rest
  _ -> walkSt used rest
  where
    used = st {stUsed = name : stUsed st, stPending = Nothing}

-- | @--module@ decides which module the function names come from, so
-- its value is tracked as the line is walked.
record :: Text -> Text -> St -> St
record name v st
  | name == "module" = st {stModule = T.unpack v}
  | otherwise = st

matchCommand :: St -> Text -> Maybe St
matchCommand st w = case [c | c <- stCmds st, cmdName c == w] of
  (c : _) ->
    Just
      st
        { stCmds = cmdSubs c,
          stCmd = Just c,
          stOpts = cmdOpts c,
          stPos = 0,
          stPending = Nothing
        }
  [] -> Nothing

consumePositional :: St -> Text -> St
consumePositional st w = case (currentPos st, maybe NoBoundary cmdBoundary (stCmd st)) of
  -- A namespace keeps the function path open (spec 11.2): the next
  -- word is a name in it.
  (Just PosFunction, _)
    | stIsNs st path -> st {stNs = path <> ".", stSawFn = True, stPending = Nothing}
    where
      path = stNs st <> kebabToSnake w
  (Just PosFunction, FunctionArgs) ->
    st {stFn = Just (stNs st <> kebabToSnake w), stNs = "", stSawFn = True, stPending = Nothing}
  (Just PosFunction, _) -> st {stPos = stPos st + 1, stNs = "", stSawFn = True, stPending = Nothing}
  (Just PosCommandWord, ProgramArgs) -> st {stOpaque = True, stPending = Nothing}
  _ -> st {stPos = stPos st + 1, stPending = Nothing}

currentPos :: St -> Maybe PosSpec
currentPos st = case stCmd st of
  Just c -> case drop (stPos st) (cmdPos c) of
    (p : _) -> Just p
    [] -> Nothing
  Nothing -> Nothing

-- | A word that is an option: its long name (or a short name without
-- the dash) and, for the @--opt=value@ form, the value.
optWord :: Text -> Maybe (Text, Maybe Text)
optWord w
  | w == "--" || w == "-" = Nothing
  | Just body <- T.stripPrefix "--" w =
      let (name, rest) = T.break (== '=') body
       in Just (name, if T.null rest then Nothing else Just (T.drop 1 rest))
  | Just body <- T.stripPrefix "-" w, not (T.null body) = Just (body, Nothing)
  | otherwise = Nothing

-- | Like 'optWord', but for the word being typed, where a bare @-@ or
-- @--@ is the beginning of an option rather than the separator it
-- would be in a completed word.
cursorOptWord :: Text -> Maybe (Text, Maybe Text)
cursorOptWord w
  | w == "-" || w == "--" = Just ("", Nothing)
  | otherwise = optWord w

lookupOpt :: [Opt] -> Text -> Maybe Opt
lookupOpt opts name =
  case [o | o <- opts, optLong o == name || sameShort o] of
    (o : _) -> Just o
    [] -> Nothing
  where
    -- Two options with no short form are not the same option.
    sameShort o = case (optShort o, T.unpack name) of
      (Just c, [n]) -> c == n
      _ -> False

-- | The word under the cursor decides which position the request is
-- in.
atCursor :: St -> Text -> Plan
atCursor st _ | stOpaque st = PNothing
atCursor st cur = case stFn st of
  Just fn
    | stAfterSep st -> PNothing
    | otherwise -> case cursorOptWord cur of
        Just (name, Just v) -> PFnValue (stModule st) fn name v ("--" <> name <> "=")
        Just _ -> PFnFlags (stModule st) fn (stFnUsed st) cur
        Nothing -> case stPendingFn st of
          Just param -> PFnValue (stModule st) fn param cur ""
          Nothing -> PFnArg (stModule st) fn (stFnPos st)
  Nothing -> case cursorOptWord cur of
    Just (name, Just v) -> case optValue =<< lookupOpt (stOpts st) name of
      Just spec -> POptValue spec v ("--" <> name <> "=")
      Nothing -> PNothing
    Just _ -> POptions (stOpts st) (stUsed st) cur
    Nothing -> case stPending st of
      Just spec -> POptValue spec cur ""
      Nothing
        | not (null (stCmds st)) -> PCommands (map cmdSummary (stCmds st)) cur
        | otherwise -> case currentPos st of
            Just PosFunction -> PFunctionName (stModule st) (stNs st) cur
            Just PosCommandWord -> PCommandWord (stModule st) cur
            Just PosDepName -> PDepName (stModule st) cur
            Just PosShell -> PShellName cur
            Just PosFree -> PFree
            Just (PosPath kind) -> POptValue (VPath kind) cur ""
            Nothing -> PNothing

-- The index --------------------------------------------------------------------

data CompleteIndex = CompleteIndex
  { ciDecls :: [IndexDecl],
    -- | Command words (spec 5) with the source text of the
    -- environment they were declared on.
    ciCommands :: [(Text, Maybe Text)],
    -- | Top-level map literals by binding name, for @\@complete
    -- \@keys@.
    ciMapKeys :: Map.Map Text [Text],
    -- | Re-exports (spec 5), as the published name, the name in the
    -- module it comes from, and that module's import path.
    ciReexports :: [(Text, Text, Text)],
    -- | Namespace re-exports (spec 5), as the namespace and the
    -- import path of the module it refers to.
    ciNamespaces :: [(Text, Text)]
  }
  deriving (Show, Eq)

data IndexDecl = IndexDecl
  { idName :: Text,
    -- | A function declaration, or a binding whose value is a lambda.
    idCallable :: Bool,
    idHidden :: Bool,
    idInternal :: Bool,
    -- | False when a positional parameter is an @Environment@
    -- (spec 11.2).
    idCliCallable :: Bool,
    idSummary :: Maybe Text,
    idParams :: [IndexParam]
  }
  deriving (Show, Eq)

data IndexParam = IndexParam
  { ipName :: Text,
    ipKind :: ParamKind,
    ipEnvironment :: Bool,
    ipTypeText :: Maybe Text,
    ipDoc :: Maybe Text,
    ipValues :: ParamValues,
    -- | A keyword parameter that is a flag on the command line: it
    -- takes the next word only when that is @true@ or @false@ (spec
    -- 11.2).
    ipFlag :: Bool
  }
  deriving (Show, Eq)

-- | A parameter's value candidates, before the module is consulted
-- for @\@keys@.
data ParamValues = PvSpec ValueSpec | PvKeys Text
  deriving (Show, Eq)

loadIndex :: Resolver -> FilePath -> IO CompleteIndex
loadIndex r = go reexportDepth Set.empty
  where
    go depth seen path = do
      txt <- resolveRead r path
      let idx = maybe (CompleteIndex [] [] Map.empty [] []) (buildIndex path) txt
      if depth <= 0
        then pure idx
        else do
          reexported <- concat <$> mapM (follow depth (Set.insert path seen) path) (ciReexports idx)
          qualified <- concat <$> mapM (followNs depth (Set.insert path seen) path) (ciNamespaces idx)
          pure idx {ciDecls = ciDecls idx <> reexported <> qualified}

    -- A function the module re-exports is one of its public functions
    -- (spec 5, 11.2), so it is offered under the name the module
    -- publishes. Only a local path is followed: a dependency lives in
    -- the cache, and completion reads nothing beyond the project.
    follow depth seen path (visible, original, from)
      | isLocal from,
        let target = normalise (takeDirectory path </> T.unpack from),
        not (target `Set.member` seen) = do
          sub <- go (depth - 1) seen target
          pure [d {idName = visible} | d <- ciDecls sub, idName d == original, not (idInternal d)]
      | otherwise = pure []

    -- The public functions of a namespace the module re-exports are
    -- its functions too, under their qualified name (spec 5, 11.2).
    followNs depth seen path (ns, from)
      | isLocal from,
        let target = normalise (takeDirectory path </> T.unpack from),
        not (target `Set.member` seen) = do
          sub <- go (depth - 1) seen target
          pure [d {idName = ns <> "." <> idName d} | d <- ciDecls sub, not (idInternal d)]
      | otherwise = pure []

    isLocal from = "./" `T.isPrefixOf` from || "../" `T.isPrefixOf` from

-- | How many re-exports deep completion follows a name. The module
-- graph is acyclic, so this only bounds a pathological project.
reexportDepth :: Int
reexportDepth = 8

-- | The index of a module, from its source text alone.
--
-- When the module parses, everything comes from the surface syntax
-- and its documentation comments. When it does not — the usual state
-- of a module being edited in another window — declaration heads are
-- recovered by a line scan, so that names and keyword parameters
-- survive a syntax error.
buildIndex :: FilePath -> Text -> CompleteIndex
buildIndex path src = case parseModule path src of
  Right m -> fromModule path src m
  Left _ -> scanIndex src

fromModule :: FilePath -> Text -> AST.Module -> CompleteIndex
fromModule path src m =
  CompleteIndex
    { ciDecls = mapMaybe decl (AST.moduleDecls m),
      ciCommands = concatMap commandWords (AST.moduleDecls m),
      ciMapKeys = Map.fromList (mapMaybe mapBinding (AST.moduleDecls m)),
      ciReexports =
        [ (maybe n id a, n, from)
        | AST.Decl _ (AST.DExportFrom specs from) <- AST.moduleDecls m,
          AST.ImportSpec _ n a <- specs
        ],
      ciNamespaces =
        [ (alias, from)
        | AST.Decl _ (AST.DExportNamespace alias from) <- AST.moduleDecls m
        ]
    }
  where
    comments = either (const []) snd (lexTokensWithComments path src)

    decl d = do
      n <- declaredName d
      let doc = docFor d
          ps = map (param doc) (declParams d)
      pure
        IndexDecl
          { idName = n,
            idCallable = isFunctionDecl d,
            idHidden = docHidden doc,
            idInternal = n `Set.member` AST.moduleInternal m,
            idCliCallable =
              not (any (\p -> ipKind p == ParamPositional && ipEnvironment p) ps),
            idSummary = docSummary doc,
            idParams = ps
          }

    param doc p = case AST.paramF p of
      AST.PPositional n _ ty -> build n ParamPositional ty False
      AST.PVariadic n ty -> build n ParamVariadic ty False
      AST.PKeyword n _ ty d -> build n ParamKeyword ty (isFlagAnnot ty d)
      where
        build n kind ty flag =
          IndexParam
            { ipName = n,
              ipKind = kind,
              ipEnvironment = isEnvType ty,
              ipTypeText = typeText <$> ty,
              ipDoc = lookup n (docParams doc),
              ipValues = valuesFor doc n ty,
              ipFlag = flag
            }

    -- Read from the annotation, or from a Bool literal default.
    isFlagAnnot ty d = case ty of
      Just (AST.SType _ AST.SBool) -> True
      Just (AST.SType _ (AST.SUnion [AST.SType _ AST.SBool, AST.SType _ AST.SNull])) -> True
      Just (AST.SType _ (AST.SUnion [AST.SType _ AST.SNull, AST.SType _ AST.SBool])) -> True
      Just _ -> False
      Nothing -> case d of
        Just (AST.Expr _ (AST.EBool _)) -> True
        _ -> False

    valuesFor doc n ty = case lookup n (docComplete doc) of
      Just spec -> completeTag spec
      Nothing
        | isBoolType ty -> PvSpec (VChoices [("true", Nothing), ("false", Nothing)])
        | otherwise -> PvSpec VShellFile

    docFor d = case AST.declSpan d of
      Span (Position _ l _) _ -> maybe emptyDoc parseDoc (docBlockAbove src comments l)
      NoSpan -> emptyDoc

    -- @command { "go", "gofmt" } on #golang:1.25@ (spec 5). The
    -- environment is shown as it was written, never resolved. An
    -- imported word is shown with the module it comes from: the index
    -- reads one file, and resolving the import would mean loading
    -- another.
    commandWords d = case AST.declF d of
      AST.DCommand names env _ ->
        [(w, environmentText env) | Spanned _ w <- names]
      AST.DImportCommands names from ->
        [(w, Just (importedFrom from)) | Spanned _ w <- names]
      AST.DExportCommandsFrom names from ->
        [(w, Just (importedFrom from)) | Spanned _ w <- names]
      _ -> []

    environmentText e = case T.strip (spanText src (AST.exprSpan e)) of
      "" -> Nothing
      t -> Just t

    mapBinding d = case AST.declF d of
      AST.DValue n _ _ (AST.Expr _ (AST.EObject fields)) ->
        Just (n, [k | (Spanned _ k, _) <- fields])
      _ -> Nothing

-- | How a command word brought in from another module is described:
-- by the module, since its environment is not in this file.
importedFrom :: Text -> Text
importedFrom path = "from \"" <> path <> "\""

-- | The words of an @\@complete@ tag (spec 3.1).
completeTag :: [Text] -> ParamValues
completeTag ws = case ws of
  ["@keys", binding] -> PvKeys binding
  ("@file" : pattern') -> PvSpec (VPath (globKind pattern'))
  ["@dir"] -> PvSpec (VPath PathDir)
  [] -> PvSpec VShellFile
  choices
    | not (any ("@" `T.isPrefixOf`) choices) -> PvSpec (VChoices [(c, Nothing) | c <- choices])
    -- Forward compatibility (spec 3.1): an unrecognised form is
    -- ignored rather than reported.
    | otherwise -> PvSpec VShellFile

-- | @\@file@ takes an optional @*.ext@ filter; anything else it is
-- given means "any file".
globKind :: [Text] -> PathKind
globKind ws = case ws of
  [p] | Just ext <- T.stripPrefix "*" p, "." `T.isPrefixOf` ext -> PathSuffix ext
  _ -> PathAny

declaredName :: AST.Decl -> Maybe Text
declaredName d = case AST.declF d of
  AST.DValue n _ _ _ -> Just n
  AST.DFunction n _ _ _ _ _ -> Just n
  _ -> Nothing

isEnvType :: Maybe AST.SType -> Bool
isEnvType (Just (AST.SType _ AST.SEnvironment)) = True
isEnvType (Just (AST.SType _ AST.SRunnable)) = True
isEnvType _ = False

isBoolType :: Maybe AST.SType -> Bool
isBoolType (Just (AST.SType _ AST.SBool)) = True
isBoolType _ = False

typeText :: AST.SType -> Text
typeText (AST.SType _ f) = case f of
  AST.SAny -> "Any"
  AST.SNumber -> "Number"
  AST.SString -> "String"
  AST.SBool -> "Bool"
  AST.SNull -> "Null"
  AST.SVoid -> "Void"
  AST.SEnvironment -> "Environment"
  AST.SRunnable -> "Runnable"
  AST.SArray t -> "Array<" <> typeText t <> ">"
  AST.SMap k t -> "Map<" <> typeText k <> ", " <> typeText t <> ">"
  AST.SRecord _ -> "Record"
  AST.SAsyncHandle t -> "AsyncHandle<" <> typeText t <> ">"
  AST.SFunction ps rt -> "(" <> T.intercalate ", " (map typeText ps) <> ") => " <> typeText rt
  AST.SNamed ns n as ->
    maybe n (\q -> q <> "." <> n) ns
      <> (if null as then "" else "<" <> T.intercalate ", " (map typeText as) <> ">")
  AST.SUnion ts -> T.intercalate " | " (map typeText ts)
  AST.SRefined r t e -> typeText t <> " " <> refinementKeyword r <> " " <> AST.renderPredicate e

-- | What survives a module that does not parse: the head of every
-- top-level declaration, and the keyword parameters written in its
-- parameter list.
scanIndex :: Text -> CompleteIndex
scanIndex src =
  CompleteIndex
    (mapMaybe declOfLine (T.lines src))
    (concatMap commandsOfLine (T.lines src))
    Map.empty
    (concatMap reexportsOfLine (T.lines src))
    (concatMap namespacesOfLine (T.lines src))
  where
    -- @export * as db from "./db.lask"@, read as text.
    namespacesOfLine l = case T.words l of
      ["export", "*", "as", alias, "from", from]
        | T.length from >= 2 -> [(alias, T.dropAround (== '"') from)]
      _ -> []

    -- @export { a, b as c } from "./lib.lask"@, read as text. Only a
    -- list that closes on its own line is read.
    reexportsOfLine l = case T.stripPrefix "export" l >>= T.stripPrefix "{" . T.stripStart of
      Nothing -> []
      Just rest ->
        let (inside, after) = T.breakOn "}" rest
            from = T.dropAround (== '"') . T.strip <$> T.stripPrefix "from" (T.strip (T.drop 1 after))
         in case from of
              Just path
                | not (T.null after) ->
                    [ (visible, original, path)
                    | spec <- T.splitOn "," inside,
                      (original, visible) <- case T.words spec of
                        [a] -> [(a, a)]
                        [a, "as", b] -> [(a, b)]
                        _ -> []
                    ]
              _ -> []

    -- @command { "go", "gofmt" } on #golang:1.25@, its @export@ and
    -- @internal@ forms, and @import command { "go" } from "tools"@,
    -- read as text. Only a list that closes on its own line is read.
    commandsOfLine l = case mapMaybe openWords commandHeads of
      [] -> []
      rest : _ ->
        let (inside, after) = T.breakOn "}" rest
            tailText = T.strip (T.drop 1 after)
            described
              | Just env <- T.stripPrefix "on " tailText = Just (T.strip env)
              | Just path <- T.stripPrefix "from " tailText =
                  Just (importedFrom (T.dropAround (== '"') (T.strip path)))
              | otherwise = Nothing
         in [ (w, described)
            | not (T.null after),
              chunk <- T.splitOn "," inside,
              let w = T.dropAround (== '"') (T.strip chunk),
              not (T.null w),
              not ("\"" `T.isInfixOf` w)
            ]
      where
        openWords h = T.stripPrefix h l >>= T.stripPrefix "{" . T.stripStart

    commandHeads = ["command", "export command", "internal command", "import command"]

    declOfLine l = do
      let (name, rest) = T.span isNameChar l
          body = T.dropWhile (== ' ') rest
      if T.null name || not (startsDecl l) || not (isHead body)
        then Nothing
        else
          Just
            IndexDecl
              { idName = name,
                idCallable = "(" `T.isPrefixOf` body,
                idHidden = False,
                idInternal = False,
                idCliCallable = True,
                idSummary = Nothing,
                idParams = map keyword (keywordsOf body)
              }

    isHead body = any (`T.isPrefixOf` body) ["(", "=", ":"]

    keyword n =
      IndexParam
        { ipName = n,
          ipKind = ParamKeyword,
          ipEnvironment = False,
          ipTypeText = Nothing,
          ipDoc = Nothing,
          ipValues = PvSpec VShellFile,
          ipFlag = False
        }

    -- A declaration head starts in column 1 with a lower identifier.
    startsDecl l = case T.uncons l of
      Just (c, _) -> c == '_' || (c >= 'a' && c <= 'z')
      Nothing -> False

    keywordsOf body =
      nub
        [ n
        | chunk <- T.split (`elem` (" ,(" :: String)) body,
          Just afterDashes <- [T.stripPrefix "--" chunk],
          let n = T.takeWhile isNameChar afterDashes,
          not (T.null n)
        ]

isNameChar :: Char -> Bool
isNameChar c = isAlphaNum c || c == '_'

-- Scripts ----------------------------------------------------------------------

data Shell = Bash | Zsh | Fish
  deriving (Show, Eq)

parseShell :: String -> Maybe Shell
parseShell s = case s of
  "bash" -> Just Bash
  "zsh" -> Just Zsh
  "fish" -> Just Fish
  _ -> Nothing

shellName :: Shell -> Text
shellName s = case s of
  Bash -> "bash"
  Zsh -> "zsh"
  Fish -> "fish"

shellDesc :: Shell -> Text
shellDesc s = case s of
  Bash -> "Script for bash"
  Zsh -> "Script for zsh (a #compdef file)"
  Fish -> "Script for fish"

-- | The script is static: every decision lives in the binary, so an
-- installed script keeps working across upgrades.
completionScript :: Shell -> Text
completionScript sh = case sh of
  Bash -> bashScript
  Zsh -> zshScript
  Fish -> fishScript

-- | bash has nowhere to render a description, so only the value
-- before the tab is kept. @compopt@ is guarded because macOS still
-- ships bash 3.2, which does not have it.
bashScript :: Text
bashScript =
  T.unlines
    [ "# lask completion for bash. Generated by `lask completion bash`.",
      "_lask() {",
      "    # IFS is deliberately left alone: bash 3.2, which macOS still",
      "    # ships, mis-expands \"${array[@]:off:len}\" when IFS is changed.",
      "    local line directive=0 cur w i",
      "    local -a raw merged",
      "    raw=(\"${COMP_WORDS[@]:1:COMP_CWORD-1}\" \"${COMP_WORDS[COMP_CWORD]}\")",
      "    merged=()",
      "    # bash splits words at '=' (COMP_WORDBREAKS); rejoin them so",
      "    # that --opt=value reaches lask as the single word it is.",
      "    for w in \"${raw[@]}\"; do",
      "        i=$(( ${#merged[@]} - 1 ))",
      "        if [[ ${#merged[@]} -gt 0 && ( $w == \"=\" || ${merged[$i]} == *= ) ]]; then",
      "            merged[$i]=\"${merged[$i]}$w\"",
      "        else",
      "            merged+=(\"$w\")",
      "        fi",
      "    done",
      "    cur=\"${merged[$(( ${#merged[@]} - 1 ))]}\"",
      "    COMPREPLY=()",
      "    while read -r line; do",
      "        [[ -z $line ]] && continue",
      "        case $line in",
      "            :*) directive=\"${line#:}\" ;;",
      "            _lask_help*) ;;",
      "            *) COMPREPLY+=(\"${line%%$'\\t'*}\") ;;",
      "        esac",
      "    done < <(\"${COMP_WORDS[0]}\" __complete -- \"${merged[@]}\" 2>/dev/null)",
      "    if (( directive & 1 )); then",
      "        COMPREPLY=()",
      "        return 0",
      "    fi",
      "    # bash replaces only the fragment after the '=' it split on.",
      "    if [[ $cur == *=* ]]; then",
      "        COMPREPLY=(\"${COMPREPLY[@]#*=}\")",
      "    fi",
      "    if type compopt &>/dev/null; then",
      "        (( directive & 4 )) && compopt +o default",
      "        (( directive & 2 )) && compopt -o nospace",
      "    fi",
      "    return 0",
      "}",
      "complete -o default -F _lask lask"
    ]

-- | zsh renders the descriptions through @_describe@ and the active
-- help lines through @_message@. The file works both in @fpath@ and
-- when sourced directly.
zshScript :: Text
zshScript =
  T.unlines
    [ "#compdef lask",
      "# lask completion for zsh. Generated by `lask completion zsh`.",
      "",
      "_lask() {",
      "    local -a args cands helps copts response",
      "    local line directive=0 value desc",
      "",
      "    args=(\"${(@)words[2,CURRENT]}\")",
      "    (( ${#args} < CURRENT - 1 )) && args+=('')",
      "",
      "    response=(\"${(@f)$(${words[1]} __complete -- \"${args[@]}\" 2>/dev/null)}\")",
      "",
      "    for line in \"${response[@]}\"; do",
      "        if [[ $line == :* ]]; then",
      "            directive=\"${line#:}\"",
      "        elif [[ $line == _lask_help$'\\t'* ]]; then",
      "            helps+=(\"${line#*$'\\t'}\")",
      "        elif [[ -n $line ]]; then",
      "            value=\"${line%%$'\\t'*}\"",
      "            desc=\"${line#*$'\\t'}\"",
      "            if [[ $desc == $line ]]; then",
      "                cands+=(\"${value//:/\\\\:}\")",
      "            else",
      "                cands+=(\"${value//:/\\\\:}:$desc\")",
      "            fi",
      "        fi",
      "    done",
      "",
      "    (( directive & 1 )) && return 1",
      "    (( directive & 2 )) && copts=(-S '')",
      "",
      "    (( ${#cands} )) && _describe -t lask-candidates lask cands $copts",
      "    for line in \"${helps[@]}\"; do",
      "        _message -r \"$line\"",
      "    done",
      "    (( directive & 4 )) || _files",
      "    return 0",
      "}",
      "",
      "if [ \"$funcstack[1]\" = \"_lask\" ]; then",
      "    _lask \"$@\"",
      "else",
      "    compdef _lask lask",
      "fi"
    ]

-- | fish takes @value\\tdescription@ natively. File completion is
-- produced by the function itself, since a @complete@ rule cannot
-- decide it per request.
fishScript :: Text
fishScript =
  T.unlines
    [ "# lask completion for fish. Generated by `lask completion fish`.",
      "",
      "function __lask_complete",
      "    set -l tokens (commandline --current-process --tokenize --cut-at-cursor)",
      "    set -l tok (commandline --current-token --cut-at-cursor)",
      "    set -l cur \"\"",
      "    if set -q tok[1]",
      "        set cur $tok[1]",
      "    end",
      "    set -e tokens[1]",
      "",
      "    set -l directive 0",
      "    for line in (lask __complete -- $tokens $cur 2>/dev/null)",
      "        if string match -q -- ':*' $line",
      "            set directive (string sub -s 2 -- $line)",
      "        else if string match -q -- '_lask_help*' $line",
      "            continue",
      "        else if test -n \"$line\"",
      "            echo $line",
      "        end",
      "    end",
      "",
      "    # Bit 4 is NoFileComp; the bits below it do not affect files.",
      "    if test (math \"$directive % 8\") -lt 4",
      "        __fish_complete_path $cur",
      "    end",
      "end",
      "",
      "complete -c lask -f -a '(__lask_complete)'"
    ]
