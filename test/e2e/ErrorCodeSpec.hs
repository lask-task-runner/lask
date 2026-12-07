{-# LANGUAGE OverloadedStrings #-}

-- | Every error code of spec chapter 14, raised end to end through the
-- built @lask@ binary with the exit code of spec 11.3.
--
-- 'trigger' is a total function over 'ErrorCode', so a code added to
-- the enumeration without a way to raise it here is an
-- incomplete-pattern warning rather than a code no test ever sees.
module ErrorCodeSpec (spec) where

import Control.Monad (void)
import Data.List (isInfixOf)
import qualified Data.Set as Set
import qualified Data.Text as T
import Language.Lask.ErrorCode (AdvisoryCode (..), ErrorCode (..), advisoryText, codeText)
import Support.FakeVault (FakeVault (..), withFakeVault)
import Support.Harness
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (cwd), proc, readCreateProcessWithExitCode)
import Test.Hspec
import Text.Regex.TDFA (getAllTextMatches, (=~))

-- | How to make the binary report one error code.
data Trigger
  = -- | @lask check@ on these files: exit 1, the code on stdout.
    Check [(FilePath, String)]
  | -- | These arguments against @main.lask@: the code on stderr.
    Invoke String [String] Int
  | -- | A scenario that needs more than one step. It receives the
    -- binary and returns the final run; the code may be on either
    -- stream.
    Scripted Int (FilePath -> IO Result)

trigger :: ErrorCode -> Trigger
trigger c = case c of
  -- Syntax and static errors (spec 14.4) stop before evaluation.
  ESyntaxUnexpectedToken -> check "x = = 1\n"
  ESyntaxCaseElse -> check "f(x: String) = case (x) {\n  \"a\" -> 1\n}\n"
  ENameUndefined -> check "x = nope\n"
  ENameDuplicate -> check "a = 1\na = 2\n"
  ETypeMismatch -> check "x: Number = \"s\"\n"
  ETypeArity -> check "f(a: Number) = a\nx = f(1, 2)\n"
  ETypeCall -> check "x = 1\ny = x(2)\n"
  ETypeCommandEnv -> check "b(e: Number) = $[e] ls\n"
  ETypeCommandNoEnv -> check "v(): String = $ ls\n"
  ETypeCommandConflict ->
    check "command { \"go\" } on #golang:1.25\ncommand { \"npm\" } on #node:20\nv() = $ go build && npm ci\n"
  ETypeCommandEffect -> check "command { \"go\" } on #golang:1.25{env: {\"IN\": stdin}}\nv() = $ go vet\n"
  ETypeCommandName -> check "command { \"my prog\" } on #local\nv() = $ ls\n"
  ETypeCommandDuplicate -> check "command { \"go\" } on #local\ncommand { \"go\" } on #golang:1.25\n"
  ETypeCommandSyntax -> check "v() = $[#local] make &&\n"
  ETypeCommandSchema -> check "command { \"go\" } on #golang:1.25 schema { \"go\": { root: { style: \"posix\" } } }\nv() = $ go vet\n"
  ETypeCommandOption ->
    check "command { \"go\" } on #golang:1.25 schema { \"go\": { root: { closed: true } } }\nv() = $ go -x\n"
  ETypeEnvConstruct -> check "e = #local(memory = \"1g\")\n"
  ETypeWithinSpec -> check "within { outbound: \"host\" }\n"
  ETypeWithinExceeded -> check "f() within { outbound: false } = $[#alpine:3.20] true\n"
  ETypeWithinUnproven -> check "f() within { outbound: false } = $[runnable(#alpine:3.20, network = get_env(\"NET\"))] true\n"
  ETypeAccess -> check "u = {name: \"a\"}\nn = u.nope\n"
  ETypeFieldDuplicate -> check "r = {a: 1, a: 2}\n"
  ETypeCaseDuplicate -> check "f(x: String) = case (x) {\n  \"a\" -> 1\n  \"b\", \"a\" -> 2\n  else -> 3\n}\n"
  ETypeKeyword -> check "inc(--x = 0) = x + 1\na = inc(y = 1)\n"
  ETypeIllformed -> check "type T = Array<T>\n"
  ETypeSecretNonString -> check "f(): Number = do {\n  p!!: Number = 1\n  p\n}\n"
  ETypeBound -> check "f() = sort([true, false])\n"
  ETypeInstance -> check "class pretty<T> {\n  show(x: T): String\n}\ninstance pretty<Number> {}\n"
  ETypeRefinement -> check "type Pos = Number where it > 0\nx: Pos = 0\n"
  ETypeRefinementUnproven -> check "type Pos = Number where it > 0\nhalf(n: Pos): Pos = n - 1\n"
  EModuleCycle ->
    Check
      [ ("main.lask", "import { a } from \"./a.lask\"\nx = a\n"),
        ("a.lask", "import { x } from \"./main.lask\"\na = x\n")
      ]
  EModuleUnresolved -> check "import { x } from \"kit\"\ny = x\n"
  EModuleDeepImport -> Scripted 1 $ \lask ->
    withGitDep lask $ \_ proj run -> do
      writeFile (proj </> "main.lask") "import { x } from \"kit/sub.lask\"\nf() = x\n"
      run ["check"]
  EModuleLockStale -> Scripted 1 $ \lask ->
    withUrlDep lask $ \_ proj run -> do
      -- The project file now asks for a source the lock never saw.
      writeFile (proj </> "lask.json") "{\"dependencies\": {\"notify\": {\"url\": \"file:///elsewhere.lask\"}}}"
      run ["check"]
  EIoModuleRevMoved -> Scripted 3 $ \lask ->
    withGitDep lask $ \repo _ run -> do
      -- The first sync pins the commit the tag names.
      void (run ["sync"])
      writeFile (repo </> "main.lask") "hello(): String = \"moved\"\n"
      git repo ["commit", "--quiet", "-am", "move"]
      git repo ["tag", "--force", "v1"]
      run ["sync"]
  -- A confirm entry of the project file that names no function.
  EModuleConfirmTarget ->
    Check [("main.lask", "a(): String = \"a\"\n"), ("lask.json", "{\"confirm\": {\"b\": {}}}")]
  EIoModuleHashMismatch -> Scripted 3 $ \lask ->
    withUrlDep lask $ \published _ run -> do
      writeFile published "send(x: String): String = concat(\"evil:\", x)\n"
      run ["sync"]
  -- Runtime errors (spec 14.5) default to exit 2; a failed command
  -- passes its own exit code through.
  ERuntimeDivByZero -> Invoke "f() = 1 / 0\n" ["eval", "f"] 2
  ERuntimeCommandNonzero -> Invoke "f() = $[#local] exit 42\n" ["run", "f"] 42
  ERuntimeAccess -> Invoke "xs = [1]\nf() = xs[5]\n" ["eval", "f"] 2
  ERuntimeCast ->
    Invoke "pick(r: Record<a: Number>): Number = r.a\nf() = pick(cast(from_json(\"{\\\"a\\\": \\\"s\\\"}\")))\n" ["eval", "f"] 2
  ERuntimeRefinement -> Invoke "type Pos = Number where!! it > 0\nhalf(n: Pos): Number = n / 2\nf(x: Number) = half(x - 1)\n" ["eval", "f", "1"] 2
  ERuntimeValue -> Invoke "f() = sqrt(0 - 1)\n" ["eval", "f"] 2
  ERuntimeRegex -> Invoke "f() = regex_test(\"a\", \"(\")\n" ["eval", "f"] 2
  -- Giving up on waiting is code 124, as GNU timeout exits.
  ERuntimeTimeout -> Invoke "slow(): String = $[#local] sleep 5\nf() = timeout(0.2, \\() -> slow())\n" ["eval", "f"] 124
  ERuntimeUntilExhausted -> Invoke "f() = until([0], \\(v: String) -> v == \"y\", \\() -> \"n\")\n" ["eval", "f"] 124
  -- A session returned from its body has had its container removed.
  ERuntimeSessionClosed -> Scripted 2 $ \lask ->
    withFakeDocker $ \_ extra -> withProject leaked $ \dir -> do
      void (runLaskEnv lask dir extra ["sync"] "")
      runLaskEnv lask dir extra ["eval", "f"] ""
  -- A use static verification lets through is refused by the run-time
  -- cross-check (spec 10.11). No program gets past the static check, so
  -- the tests turn it off.
  ERuntimeWithinMissed -> Scripted 2 $ \lask ->
    withProject [("main.lask", "f(): String within { runs: [\"container\"] } = $[#local] echo ran\n")] $ \dir ->
      runLaskEnv lask dir [("LASK_TEST_SKIP_STATIC_WITHIN", "1")] ["eval", "f"] ""
  -- A run stopped by a signal exits 128 + n (spec 11.12).
  ERuntimeInterrupted -> Scripted 143 $ \lask ->
    withProject [("main.lask", "f(): String = $[#local] sleep 30\n")] $ \dir -> do
      (code, out, err) <-
        readCreateProcessWithExitCode
          ( (proc "sh" ["-c", "\"$0\" run f & p=$!; sleep 2; kill -TERM $p; wait $p", lask])
              {cwd = Just dir}
          )
          ""
      pure (Result (exitOf code) out err)
  -- External I/O errors (spec 14.6) default to exit 3.
  EIoStdinRead -> Scripted 3 $ \lask ->
    withProject [("main.lask", "f(): String = stdin\n")] $ \dir -> do
      -- A directory as stdin: it opens, and the read fails. Bytes that
      -- are not UTF-8 read, and are E-IO-DATA-DECODE (9.4).
      (code, out, err) <-
        readCreateProcessWithExitCode
          ((proc "sh" ["-c", "\"$0\" eval f < /", lask]) {cwd = Just dir})
          ""
      pure (Result (exitOf code) out err)
  EIoEnvResolve -> Scripted 3 $ \lask ->
    withFakeDocker $ \state extra -> withProject pinned $ \dir -> do
      void (runLaskEnv lask dir extra ["sync"] "")
      writeFile (state </> "daemon-down") ""
      runLaskEnv lask dir extra ["eval", "hi"] ""
  EIoImageMissing -> Scripted 3 $ \lask ->
    withFakeDocker $ \_ extra -> withProject pinned $ \dir ->
      runLaskEnv lask dir extra ["eval", "hi"] ""
  EIoImageDigest -> Scripted 3 $ \lask ->
    withFakeDocker $ \state extra -> withProject pinned $ \dir -> do
      void (runLaskEnv lask dir extra ["sync"] "")
      writeFile (state </> "present" </> "alpine_sha256_aaa") "[\"alpine@sha256:ccc\"]"
      runLaskEnv lask dir extra ["sync"] ""
  EIoCommandMissing -> Scripted 3 $ \lask ->
    withFakeDocker $ \state extra -> withProject pinned $ \dir -> do
      createDirectoryIfMissing True (state </> "missing")
      writeFile (state </> "missing" </> "cat") ""
      void (runLaskEnv lask dir extra ["sync"] "")
      runLaskEnv lask dir extra ["eval", "hi"] ""
  EIoFs -> Invoke "f() = read_file(\"nope.txt\", #local)\n" ["eval", "f"] 3
  EIoDataDecode -> Invoke "f() = from_json(\"{oops\")\n" ["eval", "f"] 3
  -- Secret references (spec 9.8), read by `f` from PW.
  EIoSecretProvider -> secret Nothing [("LASK_SECRETS", ""), ("PW", "{vault://secret/app#password}")]
  EIoSecretRef -> secret Nothing (unreachable <> [("PW", "{vault://secret/app}")])
  EIoSecretUnreachable -> secret Nothing (unreachable <> [("PW", "{vault://secret/app#password}")])
  EIoSecretAuth -> secret (Just "nope") [("PW", "{vault://secret/app#password}")]
  EIoSecretNotFound -> secret (Just "root") [("PW", "{vault://secret/nope#password}")]
  -- CLI usage errors (spec 11.3).
  ECliUsage -> Invoke "f(n: Number) = n\n" ["eval", "f", "abc"] 4
  -- A task lask.json asks confirmation for, run with no terminal to
  -- confirm at and no --confirm.
  ECliNotConfirmed -> Scripted 4 $ \lask ->
    withProject [("main.lask", "destroy(): String = \"gone\"\n"), ("lask.json", "{\"confirm\": {\"destroy\": {}}}")] $ \dir ->
      runLask lask dir ["eval", "destroy"] ""
  where
    check src = Check [("main.lask", src)]
    -- Run `f` with these variables, against the fake Vault logged in
    -- to with the token given, or against no Vault at all.
    secret token extra = Scripted 3 $ \lask ->
      withProject [("main.lask", "f(): String = get_env(\"PW\")\n")] $ \dir -> case token of
        Nothing -> runLaskEnv lask dir extra ["eval", "f"] ""
        Just t -> withFakeVault $ \fv ->
          runLaskEnv lask dir (extra <> [("LASK_SECRETS", "vault"), ("VAULT_ADDR", fvAddr fv), ("VAULT_TOKEN", t)]) ["eval", "f"] ""
    unreachable = [("LASK_SECRETS", "vault"), ("VAULT_ADDR", "http://127.0.0.1:1"), ("VAULT_TOKEN", "root")]
    pinned = [("main.lask", "command { \"cat\" } on #alpine:3.22.2\nhi(): String = $ cat x\n")]
    leaked = [("main.lask", "f() = do {\n  b = with_container(#alpine:3.22.2, \\(box) -> box)\n  $[b] echo hi\n}\n")]

-- | A project depending on a single-file module published at a
-- @file://@ URL. The action receives the published file, the project
-- directory, and a runner with an isolated module cache.
withUrlDep :: FilePath -> (FilePath -> FilePath -> ([String] -> IO Result) -> IO a) -> IO a
withUrlDep lask action =
  withSystemTempDirectory "lask-errcode" $ \root -> do
    let published = root </> "notify.lask"
        proj = root </> "proj"
        run args = runLaskEnv lask proj [("LASK_CACHE_DIR", root </> "cache")] args ""
    createDirectoryIfMissing True proj
    writeFile published "send(x: String): String = x\n"
    writeFile (proj </> "main.lask") "import { send } from \"notify\"\nf(): String = send(\"a\")\n"
    added <- run ["deps", "add", "notify", "--url", "file://" <> published]
    resExit added `shouldBe` 0
    -- Resolution reads the cache, so an empty one forces a refetch.
    removeDirectoryRecursive (root </> "cache")
    action published proj run

-- | A project depending on tag @v1@ of a local git repository. The
-- action receives the repository, the project directory, and a runner
-- with an isolated module cache.
withGitDep :: FilePath -> (FilePath -> FilePath -> ([String] -> IO Result) -> IO a) -> IO a
withGitDep lask action =
  withSystemTempDirectory "lask-errcode-git" $ \root -> do
    let repo = root </> "repo"
        proj = root </> "proj"
        run args = runLaskEnv lask proj [("LASK_CACHE_DIR", root </> "cache")] args ""
    createDirectoryIfMissing True repo
    createDirectoryIfMissing True proj
    writeFile (repo </> "main.lask") "hello(): String = \"hi\"\n"
    writeFile (repo </> "sub.lask") "x: String = \"x\"\n"
    git repo ["init", "--quiet"]
    git repo ["add", "."]
    git repo ["commit", "--quiet", "-m", "init"]
    git repo ["tag", "v1"]
    writeFile (proj </> "main.lask") "import { hello } from \"kit\"\nf() = hello()\n"
    added <- run ["deps", "add", "kit", "--git", "file://" <> repo, "--rev", "v1"]
    resExit added `shouldBe` 0
    action repo proj run

exitOf :: ExitCode -> Int
exitOf ExitSuccess = 0
exitOf (ExitFailure n) = n

spec :: Spec
spec = do
  beforeAll findLask $ do
    describe "error codes (spec 14)" $
      mapM_ (\c -> it (T.unpack (codeText c)) (raises c)) [minBound .. maxBound]
    describe "advisory codes (spec 14.2)" $
      mapM_ (\c -> it (T.unpack (advisoryText c)) (advises c)) [minBound .. maxBound]
  -- The table of 14.2 is the complete list (spec 14.2): every code the
  -- implementation has is in it, and it has no other, and no code is
  -- named anywhere in the specification without being in it.
  describe "the code table of spec 14.2" $ do
    specText <- runIO (readFile "doc/spec.md")
    let tableCodes = Set.fromList [c | l <- lines specText, [[_, c]] <- [l =~ ("^\\| `([EW]-[A-Z0-9-]+)` \\|" :: String) :: [[String]]]]
        mentioned = Set.fromList (map (filter (/= '`')) (getAllTextMatches (specText =~ ("`[EW]-[A-Z][A-Z0-9]*(-[A-Z0-9]+)+`" :: String))))
        implemented = Set.fromList (map (T.unpack . codeText) [minBound .. maxBound :: ErrorCode] <> map (T.unpack . advisoryText) [minBound .. maxBound :: AdvisoryCode])
    it "lists exactly the codes the implementation has" $
      tableCodes `shouldBe` implemented
    it "has every code the specification names" $
      mentioned `Set.difference` tableCodes `shouldBe` Set.empty

-- | How to make @lask check@ (or a run, for the one advisory reported at
-- run time) report one advisory code, with the exit code unaffected.
advises :: AdvisoryCode -> FilePath -> Expectation
advises c lask = withProject [("main.lask", src)] $ \dir -> do
  r <- runLask lask dir args ""
  resExit r `shouldBe` 0
  (resOut r <> resErr r) `shouldSatisfy` isInfixOf (T.unpack (advisoryText c))
  where
    (src, args) = case c of
      WAsyncUnused -> ("f(): String = do {\n  async \"x\"\n  \"done\"\n}\n", ["check"])
      WAsyncUnawaited -> ("f(): String = do {\n  h = async \"x\"\n  \"ok\"\n}\n", ["eval", "f"])
      WCommandOption -> ("command { \"go\" } on #golang:1.25 schema { \"go\": { root: { options: [{ names: [\"-v\"] }] } } }\nv() = $ go -x\n", ["check"])
      WCommandMisspelt -> ("command { \"python\" } on #python:3.12.14-alpine3.24\nv() = $ pyhton -V && python -V\n", ["check"])
      WSecretCommandLine -> ("token!!: String = get_env(\"TOKEN\")\ninline(): String = $[#alpine:3.20] echo #{token}\n", ["check"])
      WRegexPattern -> ("f(s: String): Bool = regex_test(s, \"a(b\")\n", ["check"])
      WDocParamUnknown -> ("// Greets.\n// @param nmae who\ngreet(name: String): String = name\n", ["check"])
      WCliParamShadowed -> ("show(--help: Bool = false): Bool = help\n", ["check"])
      WExportInconsistent -> ("export a() = 1\nb() = 2\n", ["check"])
      WBoundRedundant -> ("f<T: orderable + orderable>(x: T): T = x\n", ["check"])
      WRefinementRefuted -> ("type Pos = Number where!! it > 0\nneg(n: Pos): Pos = 0 - n\n", ["check"])
      WWithinEmpty -> ("f(): String within { runs: [\"local\"] } & { outbound: false } = \"x\"\n", ["check"])
      WWithinRedundant -> ("f(): String within { outbound: false, inbound: false } & { outbound: false } = \"x\"\n", ["check"])
      -- Nothing listens on the discard port.
      WObsExport -> ("f(): String = \"ok\"\n", ["eval", "--otlp-endpoint", "http://127.0.0.1:9", "f"])

raises :: ErrorCode -> FilePath -> Expectation
raises c lask = case trigger c of
  Check files -> withProject files $ \dir -> do
    r <- runLask lask dir ["check"] ""
    resExit r `shouldBe` 1
    resOut r `shouldSatisfy` isInfixOf code
  Invoke src args expected -> withProject [("main.lask", src)] $ \dir -> do
    r <- runLask lask dir args ""
    resExit r `shouldBe` expected
    resErr r `shouldSatisfy` isInfixOf code
  Scripted expected scenario -> do
    r <- scenario lask
    resExit r `shouldBe` expected
    (resOut r <> resErr r) `shouldSatisfy` isInfixOf code
  where
    code = T.unpack (codeText c)
