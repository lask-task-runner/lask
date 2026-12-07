{-# LANGUAGE OverloadedStrings #-}

-- | Implication between access constraints (spec 10.11), against the
-- checker it decides about: 'implies' holds exactly when every use
-- 'checkAccess' finds within the first is within the second.
module Language.Lask.AccessImpliesSpec (spec) where

import Data.Text (Text)
import Language.Lask.Access
import Language.Lask.Span (Span (..))
import Test.Hspec
import Test.QuickCheck hiding (within, witnesses)

spec :: Spec
spec = do
  describe "implies" $ do
    it "is exact: it fails only where the first admits a use the second does not" $
      withMaxSuccess 2000 . property $ \(Con a) (Con b) ->
        let admitted = [u | u <- witnesses a b, within a u]
            counter = [u | u <- admitted, not (within b u)]
         in counterexample (show counter) (implies a b === null counter)

    it "is sound on any use" $
      withMaxSuccess 2000 . property $ \(Con a) (Con b) (Use u) ->
        -- Most pairs are not implied, so this is a plain implication
        -- rather than a precondition that would discard them.
        let ok = not (implies a b && within a u) || within b u
         in counterexample (show u) ok

    it "is reflexive and transitive" $
      withMaxSuccess 1000 . property $ \(Con a) (Con b) (Con c) ->
        implies a a .&&. (implies a b && implies b c ==> implies a c)

    it "compares secrets by the names they give" $ do
      let named ns = noConstraint {conSecrets = Just (SecretsNamed [(n, NoSpan) | n <- ns])}
      implies (named ["token"]) (named ["token", "key"]) `shouldBe` True
      implies (named ["token", "key"]) (named ["token"]) `shouldBe` False
      implies noConstraint {conSecrets = Just SecretsNone} (named ["token"]) `shouldBe` True
      implies (named ["token"]) noConstraint {conSecrets = Just SecretsNone} `shouldBe` False
      implies noConstraint (named []) `shouldBe` False

  describe "admitsNothing" $ do
    it "holds of terms no single use fits" $ do
      admitsNothing [noConstraint {conRuns = Just [ProfileLocal]}, noConstraint {conOutbound = Just (BoundClass NetNone)}] `shouldBe` True
      admitsNothing [noConstraint {conRuns = Just [ProfileLocal]}, noConstraint {conRuns = Just [ProfileContainer]}] `shouldBe` True

    it "agrees with the uses that fit every term" $
      withMaxSuccess 2000 . property $ \(Con a) (Con b) ->
        admitsNothing [a, b] === null [u | u <- witnesses a b, within a u, within b u]

within :: Constraint -> AccessSet -> Bool
within c u = null (checkAccess c u)

-- | Uses that tell constraints apart: the host, and containers that
-- reach as little as any constraint admits in every component but one,
-- in which they reach as far as either constraint names, or further.
-- Within is checked component by component, so these are enough.
witnesses :: Constraint -> Constraint -> [AccessSet]
witnesses a b =
  HostAccess "the host"
    : base
    : [AccessSet (Just t) none (Just quiet) closed | t <- fileTables]
    <> [AccessSet nothing (Just [v]) (Just quiet) closed | v <- vols]
    <> [AccessSet nothing none (Just n) closed | n <- nets]
    <> [AccessSet nothing none (Just quiet) (Just [p]) | p <- pubs]
  where
    nothing = Just (accessScalar ModeNone)
    none = Just []
    quiet = NetReach NetNone (Just "none")
    closed = Just []
    base = AccessSet nothing none (Just quiet) closed
    cs = [a, b]
    fileTables = accessScalar ModeRw : accessScalar ModeRo : [t | c <- cs, Just t <- [conFiles c]]
    vols =
      [Volume src "/t" m | c <- cs, Just (VolumesListed l) <- [conVolumes c], (src, m) <- l]
        <> [Volume src "/t" ModeRw | src <- [VolumeHost "/elsewhere", VolumeNamed "other", VolumeBase "./cache"]]
    nets =
      [NetReach NetDefault Nothing, NetReach NetHost (Just "host")]
        <> [NetEgress [e] | c <- cs, Just (BoundEgress es) <- [conOutbound c], e <- es]
        <> [NetEgress [e] | Right e <- [parseEgressEntry "elsewhere.example:443"]]
    pubs =
      [Published [ibAddr e] (ibPorts e) | c <- cs, Just (InboundListed es) <- [conInbound c], e <- es]
        <> [parsePublish "8080:80", parsePublish "80", parsePublish "192.0.2.1:8080:80"]

-- Generators --------------------------------------------------------------

newtype Con = Con Constraint
  deriving (Show)

instance Arbitrary Con where
  arbitrary = do
    files <- maybeOf (oneof [accessScalar <$> elements [ModeNone, ModeRo, ModeRw], table])
    vols <- maybeOf (oneof [pure VolumesAny, VolumesListed <$> sublistOf volumePool])
    out <- maybeOf (oneof [BoundClass <$> elements [NetNone, NetDefault], BoundEgress <$> sublistOf egressPool])
    inb <- maybeOf (oneof [pure InboundAny, InboundListed <$> sublistOf inboundPool])
    runs <- maybeOf (sublistOf [ProfileLocal, ProfileContainer])
    pure (Con noConstraint {conFiles = files, conVolumes = vols, conOutbound = out, conInbound = inb, conRuns = runs})
    where
      maybeOf g = frequency [(1, pure Nothing), (2, Just <$> g)]
      table = do
        dot <- elements ["none", "ro", "rw"]
        rest <- sublistOf [("src", "ro"), ("dist", "rw"), ("dist/x", "none"), (".git", "none"), ("src", "rw")]
        either (const (pure (accessScalar ModeRo))) pure (accessTable ((".", dot) : dedupe rest))
      dedupe kvs = [(k, v) | (i, (k, v)) <- zip [0 :: Int ..] kvs, k `notElem` map fst (take i kvs)]

newtype Use = Use AccessSet
  deriving (Show)

instance Arbitrary Use where
  arbitrary = frequency [(1, pure (Use (HostAccess "the host"))), (6, Use <$> container)]
    where
      container = do
        Con c <- arbitrary
        files <- elements [accessScalar ModeRw, accessScalar ModeNone, maybe (accessScalar ModeRo) id (conFiles c)]
        vs <- sublistOf ([Volume s "/t" m | (s, m) <- volumePool] <> [Volume (VolumeNamed "other") "/o" ModeRw])
        net <- oneof [elements [NetReach NetNone Nothing, NetReach NetDefault Nothing, NetReach NetHost Nothing], NetEgress <$> sublistOf egressPool]
        ps <- sublistOf ([Published [ibAddr e] (ibPorts e) | e <- inboundPool] <> [parsePublish "8080:80"])
        pure (AccessSet (Just files) (Just vs) (Just net) (Just ps))

volumePool :: [(VolumeSource, Mode)]
volumePool = [(VolumeHost "/data", ModeRo), (VolumeHost "/data/sub", ModeRw), (VolumeHost "/opt", ModeRw), (VolumeNamed "cache", ModeRw)]

egressPool :: [EgressEntry]
egressPool = [e | t <- ["*.github.com:443", "api.github.com:443", "registry.npmjs.org:443", "*.npmjs.org:443", "example.com:80"] :: [Text], Right e <- [parseEgressEntry t]]

inboundPool :: [InboundEntry]
inboundPool = [e | t <- ["127.0.0.1", "::1", "0.0.0.0", "::", "127.0.0.1:8000-8010", "127.0.0.1:8080", "0.0.0.0:80"] :: [Text], Right e <- [parseInboundEntry t]]
