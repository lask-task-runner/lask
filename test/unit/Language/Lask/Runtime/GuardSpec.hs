{-# LANGUAGE OverloadedStrings #-}

-- | The run-time cross-check of access constraints (spec 10.11): which
-- constraints cover a use as it runs, and what the arguments of the
-- engine client's @run@ are read to reach.
module Language.Lask.Runtime.GuardSpec (spec) where

import Control.Exception (try)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Language.Lask.Access
import Language.Lask.Builtins.Impl (RtHooks (..))
import Language.Lask.Core.Access (HeadImage (..), OptVal (..), SVal (..), Target (..), boundsOf, targetAccess, withinConstraints)
import Language.Lask.Elaborate (elaborateProgram)
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.Module.Loader (loadProgramWith)
import Language.Lask.Module.Resolve (validateProgram)
import Language.Lask.Obs.ExecLog (noLogSink)
import Language.Lask.Runtime.AsyncTrack (noAsyncTracker)
import Language.Lask.Runtime.Container (BaseMount (..), Engine (..), RunSpec (..), resolveBaseMounts, resolveVolumes, runArgs)
import Language.Lask.Runtime.Context (newRuntime)
import Language.Lask.Runtime.Eval (RtCtx (..), applyValue, mkRtCtx, topValue)
import Language.Lask.Runtime.Guard
import Language.Lask.Runtime.Value
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "the constraints that cover a use at run time" $ do
    it "are those of each call in progress" $ do
      seen <- coversOf "f(): String within { outbound: false } = g()\ng(): String = $[#alpine:3.20] true\n" "f"
      seen `shouldBe` [["within { outbound: false }"]]

    it "are none for a call no constraint covers" $ do
      seen <- coversOf "f(): String within { outbound: false } = \"x\"\ng(): String = $[#alpine:3.20] true\n" "g"
      seen `shouldBe` [[]]

    it "include the module's" $ do
      seen <- coversOf "within { volumes: false }\nf(): String within { outbound: false } = $[#alpine:3.20] true\n" "f"
      seen `shouldBe` [["within { outbound: false }", "within { volumes: false }"]]

    it "include those of the declaration that wrote a lambda, wherever it runs" $ do
      seen <- coversOf "make(): Function<String> within { outbound: false } = \\() -> $[#alpine:3.20] true\nf(): String = make()()\n" "f"
      seen `shouldBe` [["within { outbound: false }"]]

    it "are not those of whichever declaration first read a top-level value" $ do
      -- r is evaluated once, under f; g calls what it holds later, and
      -- no constraint covers g or r.
      seen <- coversOf "r = { go: \\() -> $[#alpine:3.20]{ true } }\nf(): String within { outbound: false } = r.go()\ng(): String = r.go()\nboth(): String = do {\n  f()\n  g()\n}\n" "both"
      seen `shouldBe` [["within { outbound: false }"], []]

    it "go with a computation started with async" $ do
      seen <- coversOf "f(): String within { outbound: false } = await (async $[#alpine:3.20]{ true })\n" "f"
      seen `shouldBe` [["within { outbound: false }"]]

  describe "a use that is not within them" $ do
    it "is refused in #local under a constraint that bounds files" $ do
      r <- try (guardHost (guarded noConstraint {conFiles = Just (accessScalar ModeRo)}))
      case r of
        Left (WithinMissed lf) -> do
          lfCode lf `shouldBe` Just ERuntimeWithinMissed
          failureText lf `shouldSatisfy` T.isInfixOf "#local reaches the whole host, which within { files: \"ro\" } of main.lask: f does not allow (files)"
          failureText lf `shouldSatisfy` T.isInfixOf "bug in lask"
        Right () -> expectationFailure "not refused"

    it "names the declarations it is reached through" $ do
      r <- try (guardHost (guardWith [] (Just "inner") (guardWith [bound noConstraint {conRuns = Just [ProfileContainer]}] (Just "outer") noGuard)))
      case r of
        Left (WithinMissed lf) -> failureText lf `shouldSatisfy` T.isInfixOf "reached through outer → inner"
        Right () -> expectationFailure "not refused"

    it "is not checked when nothing covers it" $
      guardHost noGuard `shouldReturn` ()

  describe "observedAccess" $ do
    it "refuses an argument it cannot account for" $
      observedAccess "/p" Nothing [] ["run", "--device", "/dev/sda", "alpine"] `shouldSatisfy` isLeft'

    it "refuses a mount it does not know" $
      observedAccess "/p" Nothing [] ["run", "--mount", "type=volume,source=v,target=/v", "alpine"] `shouldSatisfy` isLeft'

    it "reads a bind of anything but the base directory as a volume" $
      observedAccess "/p" Nothing [] ["run", "--mount", "type=bind,source=/home/me,target=/h,readonly", "alpine"]
        `shouldBe` Right (AccessSet (Just [(".", ModeNone)]) (Just [Volume (VolumeHost "/home/me") "/h" ModeRo]) (Just (NetReach NetDefault Nothing)) (Just []))

    it "reads the network of a placed container as its egress" $
      case parseEgressEntry "registry.npmjs.org:443" of
        Right e ->
          observedAccess "/p" (Just ("lask-in", [e])) [] ["run", "--network", "lask-in", "alpine"]
            `shouldBe` Right (AccessSet (Just [(".", ModeNone)]) (Just []) (Just (NetEgress [e])) (Just []))
        Left err -> expectationFailure (T.unpack err)

    it "refuses more than one network" $
      observedAccess "/p" Nothing [] ["run", "--network", "a", "--network", "b", "alpine"] `shouldSatisfy` isLeft'

    it "agrees with the static reading of the same run options" $
      withMaxSuccess 300 . property $ \(Opts opts) (Con c) -> ioProperty $
        withSystemTempDirectory "lask-guard" $ \dir -> do
          mapM_ (createDirectoryIfMissing True . (dir </>)) ["src", "dist/x", ".git"]
          static <- pure (targetAccess (Target (HeadRegistry "alpine" Nothing) (Map.map (Known . toS) (Map.filter (/= VNull) opts)) Nothing Map.empty))
          observed <- observedOf dir opts
          pure $ case observed of
            Left why -> counterexample (T.unpack why) False
            Right a ->
              counterexample (show (static, a)) $
                null (checkAccess c static) === null (checkAccess c a)
  where
    isLeft' = either (const True) (const False)

-- | The bounds of each command a function runs, by the terms their
-- constraints are written with.
coversOf :: Text -> Text -> IO [[Text]]
coversOf src name = do
  Right prog <- loadProgramWith (\p -> pure (if p == "main.lask" then Right src else Left "not found")) "main.lask"
  Right scopes <- pure (validateProgram prog)
  Right cp <- pure (elaborateProgram prog scopes)
  let cons = snd (withinConstraints prog)
  seen <- newIORef []
  let runner g _ _ = do
        atomicModifyIORef' seen (\xs -> (xs <> [sort (map bdTerm (Set.toList (gdBounds g)))], ()))
        pure (Right (0, "", ""))
  rt <- newRuntime
  ctx0 <- mkRtCtx rt cp "" (RtHooks runner (\_ _ _ -> pure (Right VVoid)) (\_ _ env body -> body env) noLogSink noAsyncTracker (\_ -> pure Nothing) noGuard)
  let ctx = ctx0 {rtBounds = boundsOf cons}
  v <- topValue ctx ("main.lask", name)
  _ <- applyValue ctx v [] []
  readIORef seen

bound :: Constraint -> Bound
bound c = Bound (renderConstraint c) "main.lask: f" c

guarded :: Constraint -> Guard
guarded c = guardWith [bound c] (Just "f") noGuard

failureText :: LaskFailure -> Text
failureText lf = case lfError lf of
  VRecord m | Just (VString t) <- Map.lookup "message" m -> t
  _ -> ""

-- | What the engine client is given for these run options, read back.
observedOf :: FilePath -> Map.Map Text Value -> IO (Either Text AccessSet)
observedOf dir opts0 = do
  let (opts1, placed) = case Map.lookup "egress" opts0 of
        Just (VArray xs) ->
          ( Map.insert "network" (VString "lask-in") (Map.delete "egress" opts0),
            Just ("lask-in", [e | VString t <- V.toList xs, Right e <- [parseEgressEntry t]])
          )
        _ -> (opts0, Nothing)
  Right opts <- resolveVolumes dir opts1
  Right mounts <- resolveBaseMounts dir opts
  let run = RunSpec dir (Just "c") "alpine" opts False False "/bin/sh" ["-c", "true"] mounts
  pure (observedAccess dir placed [k | BaseAbsent k <- mounts] (runArgs Docker run))

toS :: Value -> SVal
toS v = case v of
  VString t -> SStr t
  VBool b -> SBool b
  VArray xs -> SArr (map toS (V.toList xs))
  VMap m -> SMap [(k, toS x) | (k, x) <- Map.toAscList m]
  _ -> SNull

-- Generators --------------------------------------------------------------

newtype Opts = Opts (Map.Map Text Value)
  deriving (Show)

instance Arbitrary Opts where
  arbitrary = do
    access <- elements [Nothing, Just (VString "ro"), Just (VString "none"), Just (VString "rw")]
    table <- sublistOf [("src", "ro"), ("dist", "rw"), ("dist/x", "none"), (".git", "none"), (".env", "none")]
    dotMode <- elements ["rw", "ro", "none"]
    useTable <- arbitrary
    mountAt <- elements [Nothing, Just "/src"]
    vols <- sublistOf ["/data:/d", "/data/sub:/s:ro", "cache:/c", "/var/run/docker.sock:/sock", "/opt/tools:/t:ro"]
    egress <- frequency [(4, pure Nothing), (1, Just <$> sublistOf ["registry.npmjs.org:443", "api.github.com:443"])]
    net <- elements [Nothing, Just "none", Just "bridge", Just "host", Just "ci_net", Just "container:db"]
    pub <- sublistOf ["8080:80", "127.0.0.1:8080:80", "[::1]:9000:90", "53:53/udp", "80"]
    other <- sublistOf otherOptions
    let baseAccess
          | useTable = Just (VMap (Map.fromList ((".", VString dotMode) : [(k, VString m) | (k, m) <- table])))
          | otherwise = access
        mount = case (baseAccess, mountAt) of
          (Just (VString "none"), _) -> Nothing
          (Just (VMap m), _) | Map.lookup "." m == Just (VString "none") -> Nothing
          _ -> mountAt
        strings = VArray . V.fromList . map VString
    pure . Opts . Map.fromList $
      [("base_access", a) | Just a <- [baseAccess]]
        <> [("base_mount", VString m) | Just m <- [mount]]
        <> [("volumes", strings vols) | not (null vols)]
        <> [("publish", strings pub) | not (null pub), egress == Nothing]
        <> case egress of
          Just es -> [("egress", strings es)]
          Nothing -> [("network", VString n) | Just n <- [net]]
        <> other

-- | Run options that stay inside the container, every one of them.
otherOptions :: [(Text, Value)]
otherOptions =
  [ ("memory", VString "1g"),
    ("memory_swap", VString "2g"),
    ("memory_reservation", VString "512m"),
    ("cpus", VString "1.5"),
    ("cpu_shares", VString "512"),
    ("cpuset_cpus", VString "0-1"),
    ("cpuset_mems", VString "0"),
    ("pids_limit", VString "100"),
    ("shm_size", VString "64m"),
    ("blkio_weight", VString "300"),
    ("ulimits", VArray (V.fromList [VString "nofile=1024:2048"])),
    ("workdir", VString "/work/src"),
    ("user", VString "1000:1000"),
    ("env", VMap (Map.fromList [("A", VString "b"), ("HOME", VString "/root")])),
    ("platform", VString "linux/amd64"),
    ("hostname", VString "box"),
    ("init", VBool False),
    ("read_only", VBool True),
    ("tmpfs", VArray (V.fromList [VString "/tmp"])),
    ("cap_drop", VArray (V.fromList [VString "ALL"])),
    ("dns", VArray (V.fromList [VString "1.1.1.1"])),
    ("dns_search", VArray (V.fromList [VString "example.com"])),
    ("add_hosts", VMap (Map.fromList [("db", VString "10.0.0.2")]))
  ]

newtype Con = Con Constraint
  deriving (Show)

instance Arbitrary Con where
  arbitrary = do
    files <- oneof [pure Nothing, Just . accessScalar <$> elements [ModeNone, ModeRo, ModeRw], Just <$> elements fileTables]
    vols <- elements [Nothing, Just VolumesAny, Just (VolumesListed []), Just (VolumesListed [(VolumeHost "/data", ModeRw)]), Just (VolumesListed [(VolumeHost "/data", ModeRo), (VolumeNamed "cache", ModeRw), (VolumeHost "/opt", ModeRo)])]
    out <- elements [Nothing, Just (BoundClass NetNone), Just (BoundClass NetDefault), Just (BoundEgress [e | Right e <- [parseEgressEntry "*.npmjs.org:443"]]), Just (BoundEgress [e | t <- ["registry.npmjs.org:443", "api.github.com:443"], Right e <- [parseEgressEntry t]])]
    inb <- elements [Nothing, Just InboundAny, Just (InboundListed []), Just (InboundListed [e | t <- ["127.0.0.1", "::1"], Right e <- [parseInboundEntry t]]), Just (InboundListed [e | t <- ["0.0.0.0", "::"], Right e <- [parseInboundEntry t]])]
    runs <- elements [Nothing, Just [ProfileContainer], Just [ProfileLocal], Just [ProfileLocal, ProfileContainer]]
    pure (Con noConstraint {conFiles = files, conVolumes = vols, conOutbound = out, conInbound = inb, conRuns = runs})
    where
      fileTables = [t | Right t <- map accessTable [[(".", "ro"), ("dist", "rw")], [(".", "rw"), (".git", "none")], [(".", "rw"), (".env", "none")], [(".", "none"), ("src", "ro")]]]
