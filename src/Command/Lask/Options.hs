{-# LANGUAGE OverloadedStrings #-}

-- | CLI option definitions (spec 11.1).
module Command.Lask.Options
  ( RootCommand (..),
    CommonOpts (..),
    commonOpts,
    RunOpts (..),
    OtelServeOpts (..),
    ObsOpts (..),
    EnvsOpts (..),
    SecretsOpts (..),
    CmdOpts (..),
    FmtOpts (..),
    DepsAddSource (..),
    pRootCommand,
    runOptionsHelp,
    cmdOptionsHelp,
    argSeparator,
    protectArgSeparator,
  )
where

import Command.Lask.ArgCodec
import Command.Lask.Complete (Shell, parseShell)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Options.Applicative

data CommonOpts = CommonOpts
  { optModule :: FilePath,
    -- | Whether @--module@ was given. When it was not, 'optModule' is
    -- @main.lask@ until the entry module is looked for in the
    -- directories above (spec 11.1).
    optModuleGiven :: Bool,
    -- | @--output@: what is written to stdout (spec 11.1, 11.3). Nothing
    -- leaves it to the command, whose default 11.3 gives.
    optOutput :: Maybe OutputFormat,
    -- | @--log-format json@: what is written to stderr — logs, command
    -- execution logs, diagnostics and events — is JSON Lines (12.2).
    optLogJson :: Bool,
    optTraceId :: Maybe Text,
    optNoColor :: Bool
  }

-- | What a run reports of itself besides its logs (spec 12.9): the
-- options of the commands that evaluate, @run@, @eval@ and @cmd@.
data ObsOpts = ObsOpts
  { -- | @--summary@: a summary of the run, last on stderr.
    obsSummary :: Bool,
    -- | @--otlp-endpoint@: where the trace of the run is sent
    -- (spec 12.10), as a base endpoint.
    obsOtlpEndpoint :: Maybe Text
  }

data RunOpts = RunOpts
  { runCommon :: CommonOpts,
    runObs :: ObsOpts,
    runArgDecode :: ArgDecodeMode,
    -- | @--help@ / @-h@ before the function name. After the function
    -- name it reaches 'runArgs' instead and is handled there
    -- (spec 11.2).
    runHelp :: Bool,
    -- | @--confirm@: approve the confirmation the project file asks
    -- for (spec 11.2).
    runConfirm :: Bool,
    -- | Absent for @lask run --help@, which lists the module's
    -- functions instead of calling one.
    runFunction :: Maybe Text,
    runArgs :: [Text]
  }

-- | @lask envs list@ and @lask envs commands@ (spec 11.4).
data EnvsOpts = EnvsOpts
  { envsCommon :: CommonOpts,
    envsFunction :: [Text]
  }

-- | @lask secrets list@ \/ @check@ (spec 11.10).
data SecretsOpts = SecretsOpts
  { secretsCommon :: CommonOpts,
    secretsFunction :: [Text],
    secretsRead :: Bool
  }

-- | @lask cmd@ (spec 11.8): a declared command and everything after
-- its name, or @--help@.
data CmdOpts = CmdOpts
  { cmdCommon :: CommonOpts,
    cmdObs :: ObsOpts,
    -- | @--help@ / @-h@ before the command name, which also lists the
    -- module's commands. After the name it reaches 'cmdArgs'.
    cmdShowHelp :: Bool,
    cmdName :: Maybe Text,
    cmdArgs :: [Text]
  }

-- | @lask fmt@ (spec 11.11).
data FmtOpts = FmtOpts
  { fmtCommon :: CommonOpts,
    -- | @--check@: report the files that are not formatted, and change
    -- none.
    fmtCheck :: Bool,
    -- | @--stdin@: format standard input to standard output.
    fmtStdin :: Bool,
    -- | Files and directories; none means the project's directory.
    fmtPaths :: [FilePath]
  }

-- | @lask otel serve@ (spec 11.13): the host ports of the trace
-- viewer, and whether to leave it running in the background.
data OtelServeOpts = OtelServeOpts
  { otelDetach :: Bool,
    otelUiPort :: Int,
    otelOtlpPort :: Int
  }

data RootCommand
  = -- | @lask lsp serve@: the language server.
    CmdLspServe
  | CmdOtelServe OtelServeOpts
  | CmdOtelStop
  | CmdCheck CommonOpts
  | CmdFmt FmtOpts
  | CmdRun RunOpts
  | CmdEval RunOpts
  | CmdRepl CommonOpts
  | CmdEnvsList EnvsOpts
  | -- | @lask envs commands@, and whether @--verbose@ was given.
    CmdEnvsCommands EnvsOpts Bool
  | -- | @lask envs files@, and whether @--verbose@ was given.
    CmdEnvsFiles EnvsOpts Bool
  | CmdEnvsNetwork EnvsOpts
  | CmdEnvsAccess EnvsOpts
  | CmdEnvsSecrets EnvsOpts
  | -- | @--frozen@, @--prune@.
    CmdSync CommonOpts Bool Bool [Text]
  | CmdDepsList CommonOpts
  | -- | A dependency to show the paths to, and a depth.
    CmdDepsGraph CommonOpts (Maybe Text) (Maybe Int)
  | CmdDepsAdd CommonOpts Text DepsAddSource
  | CmdDepsRm CommonOpts Text
  | CmdSecretsList SecretsOpts
  | CmdSecretsCheck SecretsOpts
  | CmdCmd CmdOpts
  | CmdCompletion Shell
  | CmdVersion

-- | The source of a @deps add@ entry (spec 11.5).
-- | A @deps add@ source. A git source without a @--rev@ takes the
-- repository's latest release tag (spec 11.5).
data DepsAddSource = AddGit Text (Maybe Text) | AddUrl Text

-- | optparse-applicative consumes a bare @--@ itself, which would
-- erase the boundary spec 11.2 gives it (everything after @--@ is an
-- argument of the function, @--help@ included). The first one is
-- swapped for this marker before parsing, so the argument scan in
-- @run@ \/ @eval@ can still see where it was.
argSeparator :: Text
argSeparator = "\SOH--"

protectArgSeparator :: [String] -> [String]
protectArgSeparator args = case break (== "--") args of
  (before, _ : after) -> before <> [T.unpack argSeparator] <> after
  _ -> args

pCommon :: Parser CommonOpts
pCommon =
  build
    <$> optional
      ( strOption
          ( long "module"
              <> metavar "PATH"
              <> help "Path to the entry module (default: main.lask here or in the nearest directory above)"
          )
      )
    <*> optional
      ( option
          (maybeReader parseOutputFormat)
          ( long "output"
              <> metavar "text|json|pretty-json"
              <> help "What stdout is written in: the result of eval, or the report of a command"
          )
      )
    <*> option
      (maybeReader parseLogFormat)
      ( long "log-format"
          <> metavar "text|json"
          <> value False
          <> help "What stderr is written in: logs and diagnostics, as text or JSON Lines"
      )
    <*> optional (T.pack <$> strOption (long "trace-id" <> metavar "ID" <> help "Trace identifier for this execution"))
    <*> switch (long "no-color" <> help "Disable colored output")
  where
    build m out logJson tid nc = CommonOpts (maybe "main.lask" id m) (m /= Nothing) out logJson tid nc
    parseLogFormat s = case s of
      "text" -> Just False
      "json" -> Just True
      _ -> Nothing

-- | Everything after the command name belongs to the program, with no
-- interception at all (spec 11.8) — not even @--help@, which a program
-- may define itself. @noIntersperse@ gives exactly that boundary, as it
-- does for @run@ / @eval@.
--
-- A @--@ is the program's too: the marker 'protectArgSeparator' put in
-- its place is turned back into it. A @--@ before the command name only
-- ends lask's options, so the name is the word after it.
pCmdOpts :: Parser CmdOpts
pCmdOpts =
  build
    <$> pCommon
    <*> pObs
    <*> switch (long "help" <> short 'h' <> help "Show this help text and list the module's commands")
    <*> optional (T.pack <$> argument str (metavar "COMMAND"))
    <*> many (T.pack <$> argument str (metavar "ARGS..."))
  where
    build common obs showHelp name args = case name of
      Just n | n == argSeparator -> CmdOpts common obs showHelp (unmark <$> listToMaybe args) (map unmark (drop 1 args))
      _ -> CmdOpts common obs showHelp name (map unmark args)
    unmark a = if a == argSeparator then "--" else a

pObs :: Parser ObsOpts
pObs =
  ObsOpts
    <$> switch (long "summary" <> help "End with a summary of the run and its commands on stderr")
    <*> optional (T.pack <$> strOption (long "otlp-endpoint" <> metavar "URL" <> help "Send the trace of the run to this OTLP/HTTP endpoint"))

pRunOpts :: Parser RunOpts
pRunOpts =
  RunOpts
    <$> pCommon
    <*> pObs
    <*> option
      (maybeReader parseArgDecodeMode)
      ( long "arg-decode"
          <> metavar "text|json|auto"
          <> value DecodeAuto
          <> help "How to decode function arguments (default: auto)"
      )
    <*> switch
      ( long "help"
          <> short 'h'
          <> help "Show the help of FUNCTION, or list the module's functions"
      )
    <*> switch (long "confirm" <> help "Approve the confirmation lask.json asks for")
    <*> optional (T.pack <$> argument str (metavar "FUNCTION"))
    <*> many (T.pack <$> argument str (metavar "ARGS..."))

pFmtOpts :: Parser FmtOpts
pFmtOpts =
  FmtOpts
    <$> pCommon
    <*> switch (long "check" <> help "List the files that are not formatted, and change none")
    <*> switch (long "stdin" <> help "Format standard input to standard output")
    <*> many (argument str (metavar "PATH..." <> help "Files and directories to format (default: the module's directory)"))

pEnvsOpts :: Parser EnvsOpts
pEnvsOpts =
  EnvsOpts
    <$> pCommon
    <*> pFunctionPath

-- | The function a listing is for: a name, or a namespace and the
-- names after it, @db migrate@ (spec 11.2).
pFunctionPath :: Parser [Text]
pFunctionPath = many (T.pack <$> argument str (metavar "FUNCTION..."))

-- | Two deviations from the obvious parser for @run@ \/ @eval@.
--
-- @subparser@ rather than @hsubparser@: the latter installs its own
-- @--help@ in every subcommand, which would swallow the @--help@ that
-- spec 11.6 gives to @run@ \/ @eval@. Every other subcommand gets one
-- explicitly.
--
-- @noIntersperse@ rather than @forwardOptions@: both set the same
-- policy and the last one wins, and @forwardOptions@ keeps parsing
-- /known/ options after the function name, so @lask run f --module x@
-- bound @--module@ to @lask@ instead of to @f@. @noIntersperse@ turns
-- everything after the first positional into an argument, which is
-- the boundary rule of spec 11.2.
-- | The common options of a command, to read or replace: the entry
-- module is looked for once, before the command runs.
commonOpts :: Applicative f => (CommonOpts -> f CommonOpts) -> RootCommand -> f RootCommand
commonOpts f cmd = case cmd of
  CmdLspServe -> pure CmdLspServe
  CmdOtelServe o -> pure (CmdOtelServe o)
  CmdOtelStop -> pure CmdOtelStop
  CmdCheck o -> CmdCheck <$> f o
  CmdFmt o -> (\c -> CmdFmt o {fmtCommon = c}) <$> f (fmtCommon o)
  CmdRun o -> CmdRun <$> run o
  CmdEval o -> CmdEval <$> run o
  CmdRepl o -> CmdRepl <$> f o
  CmdEnvsList o -> CmdEnvsList <$> envs o
  CmdEnvsCommands o v -> (`CmdEnvsCommands` v) <$> envs o
  CmdEnvsFiles o v -> (`CmdEnvsFiles` v) <$> envs o
  CmdEnvsNetwork o -> CmdEnvsNetwork <$> envs o
  CmdEnvsAccess o -> CmdEnvsAccess <$> envs o
  CmdEnvsSecrets o -> CmdEnvsSecrets <$> envs o
  CmdSync o frozen prune fn -> (\c -> CmdSync c frozen prune fn) <$> f o
  CmdDepsList o -> CmdDepsList <$> f o
  CmdDepsGraph o n d -> (\c -> CmdDepsGraph c n d) <$> f o
  CmdDepsAdd o n s -> (\c -> CmdDepsAdd c n s) <$> f o
  CmdDepsRm o n -> (`CmdDepsRm` n) <$> f o
  CmdSecretsList o -> CmdSecretsList <$> secrets o
  CmdSecretsCheck o -> CmdSecretsCheck <$> secrets o
  CmdCmd o -> (\c -> CmdCmd o {cmdCommon = c}) <$> f (cmdCommon o)
  CmdCompletion sh -> pure (CmdCompletion sh)
  CmdVersion -> pure CmdVersion
  where
    run o = (\c -> o {runCommon = c}) <$> f (runCommon o)
    envs o = (\c -> o {envsCommon = c}) <$> f (envsCommon o)
    secrets o = (\c -> o {secretsCommon = c}) <$> f (secretsCommon o)

pRootCommand :: Parser RootCommand
pRootCommand =
  subparser
    ( commandGroup "Run tasks:"
        <> command
          "run"
          ( info
              (CmdRun <$> pRunOpts)
              (progDesc "Run a function (its result is not printed)" <> noIntersperse)
          )
        <> command
          "eval"
          ( info
              (CmdEval <$> pRunOpts)
              (progDesc "Run a function and print its result" <> noIntersperse)
          )
        <> command
          "cmd"
          ( info
              (CmdCmd <$> pCmdOpts)
              (progDesc cmdDesc <> noIntersperse)
          )
        <> command "repl" (withHelp (CmdRepl <$> pCommon) (progDesc "Start an interactive session"))
        <> metavar "COMMAND"
    )
    <|> subparser
      ( commandGroup "Set up the project:"
          <> command
            "sync"
            ( withHelp
                ( CmdSync
                    <$> pCommon
                    <*> switch (long "frozen" <> help "Fail instead of updating lask.json or the lock file")
                    <*> switch (long "prune" <> help "Remove the dependencies no .lask file of the project imports")
                    <*> pFunctionPath
                )
                (progDesc "Fetch dependencies, pull and build images (with FUNCTION, only those it uses), and write the lock file")
            )
          <> command "deps" (withHelp pDepsCommand (progDesc "List, graph, add and remove dependencies"))
          <> command "envs" (withHelp pEnvsCommand (progDesc "List environments, their images, and whether each is present"))
          <> command "secrets" (withHelp pSecretsCommand (progDesc "List and check secret references"))
          <> hidden
      )
    <|> subparser
      ( commandGroup "Develop:"
          <> command "check" (withHelp (CmdCheck <$> pCommon) (progDesc "Statically validate the module"))
          <> command "fmt" (withHelp (CmdFmt <$> pFmtOpts) (progDesc "Format the project's .lask files"))
          <> command "lsp" (withHelp pLspCommand (progDesc "Start the language server editors talk to"))
          <> command "otel" (withHelp pOtelCommand (progDesc "Start and stop a local trace viewer for runs"))
          <> command
            "completion"
            ( withHelp
                (CmdCompletion <$> argument (maybeReader parseShell) (metavar "bash|zsh|fish"))
                (progDesc "Print the shell completion script")
            )
          <> command "version" (withHelp (pure CmdVersion) (progDesc "Print the lask version"))
          <> hidden
      )
  where
    withHelp p = info (p <**> helper)

-- | The option help of @lask cmd --help@, printed before the module's
-- command list, as 'runOptionsHelp' is for @run@ / @eval@.
cmdOptionsHelp :: String
cmdOptionsHelp =
  fst (renderFailure failure "lask cmd")
  where
    failure =
      parserFailure
        defaultPrefs
        (info (CmdCmd <$> pCmdOpts) (progDesc cmdDesc <> noIntersperse))
        (ShowHelpText Nothing)
        []

cmdDesc :: String
cmdDesc = "Run a declared command in its declared environment"

-- | The option help of @run@ / @eval@, printed by @lask run --help@
-- before the module's function list (spec 11.6).
runOptionsHelp :: String -> String
runOptionsHelp subcommand =
  fst (renderFailure failure ("lask " <> subcommand))
  where
    failure =
      parserFailure
        defaultPrefs
        (info (CmdRun <$> pRunOpts) (progDesc desc <> noIntersperse))
        (ShowHelpText Nothing)
        []
    desc
      | subcommand == "eval" = "Run a function and print its result"
      | otherwise = "Run a function (result is not printed)"

pLspCommand :: Parser RootCommand
pLspCommand =
  hsubparser
    (command "serve" (info (pure CmdLspServe) (progDesc "Start the language server, on stdin and stdout")))

pOtelCommand :: Parser RootCommand
pOtelCommand =
  hsubparser
    ( command
        "serve"
        ( info
            ( fmap CmdOtelServe $
                OtelServeOpts
                  <$> switch (long "detach" <> short 'd' <> help "Leave the viewer running in the background once it is up")
                  <*> option auto (long "ui-port" <> metavar "PORT" <> value 3000 <> showDefault <> help "Host port of Grafana")
                  <*> option auto (long "otlp-port" <> metavar "PORT" <> value 4318 <> showDefault <> help "Host port of the OTLP/HTTP endpoint")
            )
            (progDesc "Run a local trace viewer (Grafana) to send the traces of runs to")
        )
        <> command "stop" (info (pure CmdOtelStop) (progDesc "Stop the trace viewer and remove it"))
    )

pEnvsCommand :: Parser RootCommand
pEnvsCommand =
  hsubparser
    ( command
        "list"
        ( info
            (CmdEnvsList <$> pEnvsOpts)
            (progDesc "List the environments, what the lock resolves them to, what requires them, and whether each image is on the container engine")
        )
        <> command
          "commands"
          ( info
              (CmdEnvsCommands <$> pEnvsOpts <*> switch (long "verbose" <> help "List each command, where it is written, in place of its programs"))
              (progDesc "List the programs tasks run in each environment")
          )
        <> command
          "files"
          ( info
              (CmdEnvsFiles <$> pEnvsOpts <*> switch (long "verbose" <> help "Also list the files read and written by path"))
              (progDesc "List the host files each environment's commands may reach")
          )
        <> command
          "network"
          ( info
              (CmdEnvsNetwork <$> pEnvsOpts)
              (progDesc "List the networks each environment's commands may reach")
          )
        <> command
          "access"
          ( info
              (CmdEnvsAccess <$> pEnvsOpts)
              (progDesc "List the host files and networks each environment's commands may reach")
          )
        <> command
          "secrets"
          ( info
              (CmdEnvsSecrets <$> pEnvsOpts)
              (progDesc "List the secrets each environment's commands are given, and how")
          )
    )

pSecretsCommand :: Parser RootCommand
pSecretsCommand =
  hsubparser
    ( command
        "list"
        ( info
            (CmdSecretsList <$> pSecretsOpts (pure False))
            (progDesc "List the secret references in the environment, without reaching any store")
        )
        <> command
          "check"
          ( info
              ( CmdSecretsCheck
                  <$> pSecretsOpts (switch (long "read" <> help "Also read each value (issues a dynamic secret, then revokes it)"))
              )
              (progDesc "Check that each store can be reached, logged in to and read from")
          )
    )
  where
    pSecretsOpts pRead =
      SecretsOpts
        <$> pCommon
        <*> pFunctionPath
        <*> pRead

pDepsCommand :: Parser RootCommand
pDepsCommand =
  hsubparser
    ( command
        "list"
        ( info
            (CmdDepsList <$> pCommon)
            (progDesc "List the dependencies, what lask.json requests and the lock pins, and whether each is in use")
        )
        <> command
          "graph"
          ( info
              ( CmdDepsGraph
                  <$> pCommon
                  <*> optional (T.pack <$> argument str (metavar "NAME" <> help "Show only the paths that reach this dependency"))
                  <*> optional (option auto (long "depth" <> metavar "N" <> help "Show N levels of dependencies"))
              )
              (progDesc "Show the dependency graph the lock records")
          )
        <> command
          "add"
          ( info
              ( CmdDepsAdd
                  <$> pCommon
                  <*> (T.pack <$> argument str (metavar "NAME"))
                  <*> pAddSource
              )
              (progDesc "Fetch a source, record it with its content hash, and cache it")
          )
        <> command
          "rm"
          ( info
              (CmdDepsRm <$> pCommon <*> (T.pack <$> argument str (metavar "NAME")))
              (progDesc "Remove a dependency no module imports, with what only it needed")
          )
    )
  where
    pAddSource =
      ( AddGit
          <$> (T.pack <$> strOption (long "git" <> metavar "URL" <> help "Git repository URL"))
          <*> optional (T.pack <$> strOption (long "rev" <> metavar "REV" <> help "Tag or commit (default: the latest release tag)"))
      )
        <|> (AddUrl . T.pack <$> strOption (long "url" <> metavar "URL" <> help "Archive or single .lask file URL"))
