{-# LANGUAGE OverloadedStrings #-}

-- | What the diagnostics of refinements (spec 4.7) say: the alias a
-- value is not, with its article, the element of a variadic parameter,
-- and a function declared in a block by its name.
module Language.Lask.Core.RefineMessageSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask (Compiled (..), compileWith)
import Language.Lask.Diagnostic (Advisory (..), Diagnostic (..))
import Language.Lask.Elaborate (CoreProgram (..))
import Language.Lask.ErrorCode (ErrorCode (..))
import Language.Lask.Runtime.Eval (indefiniteArticle)
import Support.Eval (evalWith)
import Test.Hspec

spec :: Spec
spec = do
  describe "indefiniteArticle" $ do
    it "takes 'an' before a vowel letter" $
      map indefiniteArticle ["Email", "Address", "Item", "Order", "Update", "Unknown", "Port", "Replicas", "Name"]
        `shouldBe` ["an", "an", "an", "an", "an", "an", "a", "a", "a"]
    it "takes 'a' before a U read as 'you', and before 'one' and 'eu'" $
      map indefiniteArticle ["Unit", "User", "Uuid", "Url", "Usage", "OneShot", "EuroPrice"]
        `shouldBe` ["a", "a", "a", "a", "a", "a", "a"]
    it "reads a single capital letter by its name" $
      map indefiniteArticle ["R", "S", "F", "X", "A", "B", "U", "Y"]
        `shouldBe` ["an", "an", "an", "an", "an", "a", "a", "a"]
    it "reads an acronym by the name of its first letter" $
      map indefiniteArticle ["URL", "SSHKey", "HTTPPort", "IPv4", "UUID", "JSON", "R2"]
        `shouldBe` ["a", "an", "an", "an", "a", "a", "an"]

  describe "refinement messages" $ do
    it "names an alias with the article its name takes" $ do
      ds <- errorsOf "type R = Number where it > 0\nx: R = 0\ntype URL = String where length(it) > 0\nu: URL = \"\"\n"
      map diagMessage ds
        `shouldBe` [ "the value of 'x' is 0, which is not an R (it does not satisfy 'it > 0')",
                     "the value of 'u' is \"\", which is not a URL (it does not satisfy 'length(it) > 0')"
                   ]

    it "names an alias with its article in an advisory" $ do
      as <- advisoriesOf "type R = Number where!! it > 0\nx: R = 0\n"
      map advMessage as `shouldBe` ["the value of 'x' is 0, which is not an R (it does not satisfy 'it > 0')"]

    it "names the element of a variadic parameter a constant breaks" $ do
      ds <- errorsOf "type P = Number where it > 0\nf(...ps: Array<P>): Number = size(ps)\ng(): Number = f(1, 0)\n"
      map (\d -> (diagCode d, diagMessage d)) ds
        `shouldBe` [(ETypeRefinement, "parameter 'ps' of f at [1] is 0, which is not a P (it does not satisfy 'it > 0')")]

    it "names the element of a variadic parameter not proven" $ do
      ds <- errorsOf "type P = Number where it > 0\nf(...ps: Array<P>): Number = size(ps)\nh(n: Number): Number = f(n)\nk(n: P): Number = f(n, 1)\n"
      map (\d -> (diagCode d, diagMessage d)) ds
        `shouldBe` [(ETypeRefinementUnproven, "parameter 'ps' of f at [0] is not proven to satisfy 'it > 0': it does not when n is 0")]

    it "names only the predicates a refutation breaks, with values it is reached at" $ do
      ds <- errorsOf "type Nat = Number where is_integer(it) && it >= 0\ntype V = Record<major: Nat, minor: Nat>\nbump(v: V): V where it.major > v.major = { major: v.major, minor: 0 }\n"
      map diagCode ds `shouldBe` [ETypeRefinement]
      map diagMessage ds
        `shouldSatisfy` all (T.isPrefixOf "the result of bump can never satisfy 'it.major > v.major': the check at run time fails on every way it is reached, as when v.major is ")

    it "names every predicate of a refutation none of which it breaks alone" $ do
      ds <- errorsOf "type A = Number where it > 0\ntype B = A where it < 0\nf(n: Number): B = n\n"
      map diagCode ds `shouldBe` [ETypeRefinement]
      map diagMessage ds `shouldSatisfy` all (T.isInfixOf "'it > 0' and 'it < 0'")

    it "shows values that break a check only below the least magnitude of a Number" $ do
      ds <- errorsOf "type W = Record<start: Number, end: Number> where it.start < it.end\nshift(w: W, d: Number): W = { start: w.start + d, end: w.end + d }\n"
      map diagMessage ds
        `shouldBe` ["the result of shift is not proven to satisfy 'it.start < it.end': it does not when d is -7e-324 and w.end is 8e-324 and w.start is 5e-324"]

    it "names a function declared in a block by its name" $ do
      ds <- errorsOf "f(n: Number): Number = do {\n  g(x: Number): Number where it > 0 = x\n  g(n)\n}\n"
      map diagMessage ds `shouldBe` ["the result of g is not proven to satisfy 'it > 0': it does not when x is 0"]

    it "names the parameter of a function declared in a block by its name" $ do
      ds <- errorsOf "f(n: Number): Number = do {\n  g(x: Number, --y: Number where it > 1 = 0): Number = x\n  g(n)\n}\n"
      map diagMessage ds `shouldBe` ["the default of parameter 'y' of g is 0, which does not satisfy 'it > 1'"]

    it "names the parameter of a function declared in a block by its name when it runs" $ do
      r <- evalWith (\_ _ _ -> fail "no commands") "f(): Number = do {\n  g(x: Number where!! it > 0): Number = x\n  g(0)\n}\n" "f"
      case r of
        Left (Just ERuntimeRefinement, err) -> err `shouldSatisfy` T.isInfixOf "parameter 'x' of g is 0"
        other -> expectationFailure (show other)

    it "reports a crossing inside a default once, where the function is declared" $ do
      ds <- errorsOf "type Pos = Number where it > 0\nneed(n: Pos): Number = n\nf(n: Number, --e: Number = need(n)): Number = e\ng(): Number = f(0)\n"
      map (\d -> (diagCode d, diagMessage d)) ds
        `shouldBe` [(ETypeRefinementUnproven, "parameter 'n' of need is not proven to satisfy 'it > 0': it does not when n is 0")]

-- | The errors of a one-file program.
errorsOf :: Text -> IO [Diagnostic]
errorsOf src = do
  r <- compileWith (reader src) "main.lask"
  pure (either id (const []) r)

-- | The advisories of a one-file program that has no errors.
advisoriesOf :: Text -> IO [Advisory]
advisoriesOf src = do
  r <- compileWith (reader src) "main.lask"
  case r of
    Left ds -> fail (show ds)
    Right c -> pure (cpAdvisories (compiledCore c))

reader :: Text -> FilePath -> IO (Either Text Text)
reader src p = pure (if p == "main.lask" then Right src else Left "not found")
