{-# LANGUAGE OverloadedStrings #-}

module Language.Lask.Syntax.ParserSpec (spec) where

import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import qualified Data.Text as T
import Language.Lask.Diagnostic (Diagnostic (..))
import qualified Data.Set as Set
import Data.Text (Text)
import Language.Lask.Lexer.Token (CmdStream (..), Op (..), Spanned (..))
import Language.Lask.Span (Span (NoSpan))
import Language.Lask.Syntax.AST
import Language.Lask.Syntax.Parser (parseExpr, parseModule)
import Language.Lask.Types (Refinement (..))
import Test.Hspec hiding (Arg)

-- Span-free construction helpers -------------------------------------------

pModule :: Text -> Either String [DeclF]
pModule src = case parseModule "test.lask" src of
  Left d -> Left (show d)
  Right m -> Right [f | Decl _ f <- moduleDecls (stripSpansModule m)]

-- | The top-level names carrying the @internal@ marker (spec 5).
pInternal :: Text -> Either String [Text]
pInternal src = case parseModule "test.lask" src of
  Left d -> Left (show d)
  Right m -> Right (Set.toAscList (moduleInternal m))

pExpr :: Text -> Either String ExprF
pExpr src = case parseExpr "test.lask" src of
  Left d -> Left (show d)
  Right e -> Right (exprF (stripSpansExpr e))

ex :: ExprF -> Expr
ex = Expr NoSpan

sp :: a -> Spanned a
sp = Spanned NoSpan

num :: Double -> Expr
num = ex . ENumber . realToFrac

str :: Text -> Expr
str t = ex (EString [TPChunk NoSpan t])

var :: Text -> Expr
var = ex . EVar

posArg :: Expr -> Arg
posArg = Arg NoSpan . APos

kwArg :: Text -> Expr -> Arg
kwArg n = Arg NoSpan . AKw n

ty :: STypeF -> SType
ty = SType NoSpan

stmt :: StmtF -> Stmt
stmt = Stmt NoSpan

block :: [StmtF] -> Block
block = Block NoSpan . map stmt

carm :: [Expr] -> Expr -> CaseArm
carm hs = CaseArm NoSpan (Just (ValueHeads hs))

celse :: Expr -> CaseArm
celse = CaseArm NoSpan Nothing

-- | A function declaration with no type parameters, and a plain type
-- alias: the shapes almost every test wants (spec 4.2).
dfun :: Text -> [Param] -> Maybe SType -> Expr -> DeclF
dfun n ps rt = DFunction n [] ps rt Nothing

tparam :: Text -> TypeParam
tparam v = TypeParam (Spanned NoSpan v) Nothing

dalias :: Text -> SType -> DeclF
dalias n = DTypeAlias n []

named :: Maybe Text -> Text -> STypeF
named q n = SNamed q n []

-- | A record field whose key must be present (spec 4.2).
fld :: Text -> SType -> (Spanned Text, Bool, SType)
fld n t = (sp n, False, t)

tarm :: [STypeF] -> Expr -> CaseArm
tarm hs = CaseArm NoSpan (Just (TypeHeads (map ty hs)))

spec :: Spec
spec = do
  describe "trailing commas (spec 6.5)" $ do
    it "parses a list that ends with a comma as one that does not" $ do
      let same a b = pModule a `shouldBe` pModule b
      same "x = [1, 2,]" "x = [1, 2]"
      same "x = { a: 1, \"b\": 2, }" "x = { a: 1, \"b\": 2 }"
      same "f(a: Number, --b: Number = 1,) = g(a, b = b,)" "f(a: Number, --b: Number = 1) = g(a, b = b)"
      same "type R = Record<a: Number, b: String,>" "type R = Record<a: Number, b: String>"
      same "first<T,>(xs: Array<T,>): T = xs[0]" "first<T>(xs: Array<T>): T = xs[0]"
      same "m: Map<String, Number,> = {}" "m: Map<String, Number> = {}"
      same "import { a, b, } from \"m\"" "import { a, b } from \"m\""
      same "command { \"ls\", } on #local" "command { \"ls\" } on #local"
      same "e = #alpine:3.22.2{ network: \"none\", }" "e = #alpine:3.22.2{ network: \"none\" }"
      same "f() within { outbound: false, } = 1" "f() within { outbound: false } = 1"

    it "takes no lone comma" $ do
      pModule "x = [,]" `shouldSatisfy` isLeft
      pModule "f(,) = 1" `shouldSatisfy` isLeft

  describe "declarations" $ do
    it "parses a value declaration" $
      pModule "a = 1" `shouldBe` Right [DValue "a" Public Nothing (num 1)]

    it "parses a typed value declaration" $
      pModule "a: Number = 1"
        `shouldBe` Right [DValue "a" Public (Just (ty SNumber)) (num 1)]

    it "parses a function declaration" $
      pModule "add(x: Number, y: Number): Number = x + y"
        `shouldBe` Right
          [ dfun
              "add"
              [ Param NoSpan (PPositional "x" Public (Just (ty SNumber))),
                Param NoSpan (PPositional "y" Public (Just (ty SNumber)))
              ]
              (Just (ty SNumber))
              (ex (EBin OpAdd (var "x") (var "y")))
          ]

    it "parses variadic and keyword parameters" $
      pModule "f(a, ...xs: Array<Number>, --n: Number = 3) = a"
        `shouldBe` Right
          [ dfun
              "f"
              [ Param NoSpan (PPositional "a" Public Nothing),
                Param NoSpan (PVariadic "xs" (Just (ty (SArray (ty SNumber))))),
                Param NoSpan (PKeyword "n" Public (Just (ty SNumber)) (Just (num 3)))
              ]
              Nothing
              (var "a")
          ]

    it "parses a required keyword parameter, which has no default (spec 7.5)" $
      pModule "f(--target: String, --n = 3) = target"
        `shouldBe` Right
          [ dfun
              "f"
              [ Param NoSpan (PKeyword "target" Public (Just (ty SString)) Nothing),
                Param NoSpan (PKeyword "n" Public Nothing (Just (num 3)))
              ]
              Nothing
              (var "target")
          ]

    it "rejects keyword parameters before positional ones" $
      pModule "f(--n = 1, a) = a" `shouldSatisfy` isLeft

    it "rejects variadic parameters with non-array annotation" $
      pModule "f(...xs: Number) = xs" `shouldSatisfy` isLeft

    it "parses the !! secret marker on a value declaration (spec 6.10)" $
      pModule "a!!: String = \"s\""
        `shouldBe` Right [DValue "a" Secret (Just (ty SString)) (str "s")]

    it "parses !! on positional and keyword parameters (spec 6.10)" $
      pModule "f(a!!: String, --n!!: String = \"d\") = a"
        `shouldBe` Right
          [ dfun
              "f"
              [ Param NoSpan (PPositional "a" Secret (Just (ty SString))),
                Param NoSpan (PKeyword "n" Secret (Just (ty SString)) (Just (str "d")))
              ]
              Nothing
              (var "a")
          ]

    it "rejects !! on a variadic parameter (spec 6.1)" $
      pModule "f(...xs!!: Array<String>) = xs" `shouldSatisfy` isLeft

    it "parses a type alias" $
      pModule "type Strings = Array<String>"
        `shouldBe` Right [dalias "Strings" (ty (SArray (ty SString)))]

    it "parses named imports with rename" $
      pModule "import { add, mul as times } from \"lib/math.lask\""
        `shouldBe` Right
          [ DImportNamed
              [ImportSpec NoSpan "add" Nothing, ImportSpec NoSpan "mul" (Just "times")]
              "lib/math.lask"
          ]

    it "parses namespace imports" $
      pModule "import * as m from \"lib.lask\""
        `shouldBe` Right [DImportNamespace "m" "lib.lask"]

    it "rejects renamed imports that change identifier kind" $
      pModule "import { add as Strings } from \"lib.lask\"" `shouldSatisfy` isLeft

    it "parses the visibility markers (spec 5)" $ do
      pModule "export a = 1" `shouldBe` Right [DValue "a" Public Nothing (num 1)]
      pModule "internal a = 1" `shouldBe` Right [DValue "a" Public Nothing (num 1)]
      pModule "internal type Strings = Array<String>"
        `shouldBe` Right [dalias "Strings" (ty (SArray (ty SString)))]

    it "records which names are marked internal (spec 5)" $ do
      pInternal "internal a = 1\nb = 2\ninternal c() = 3" `shouldBe` Right ["a", "c"]
      pInternal "export a = 1" `shouldBe` Right []

    it "parses a command declaration with its words in braces (spec 5)" $
      pModule "command { \"go\", \"gofmt\" } on e"
        `shouldBe` Right [DCommand [sp "go", sp "gofmt"] (var "e") Nothing]

    it "parses the schema of a command declaration (spec 5)" $ do
      pModule "command { \"go\" } on e schema s"
        `shouldBe` Right [DCommand [sp "go"] (var "e") (Just (var "s"))]
      pModule "export command { \"go\" } on e schema s"
        `shouldBe` Right [DCommand [sp "go"] (var "e") (Just (var "s"))]

    it "parses a namespace re-export (spec 5)" $
      pModule "export * as py from \"./py.lask\""
        `shouldBe` Right [DExportNamespace "py" "./py.lask"]

    it "parses an import of command words (spec 5)" $
      pModule "import command { \"node\", \"python\" } from \"tools\""
        `shouldBe` Right [DImportCommands [sp "node", sp "python"] "tools"]

    it "parses the export forms of a command declaration (spec 5)" $ do
      pModule "export command { \"go\" } on e"
        `shouldBe` Right [DCommand [sp "go"] (var "e") Nothing]
      pModule "export command { \"go\" } from \"./lib.lask\""
        `shouldBe` Right [DExportCommandsFrom [sp "go"] "./lib.lask"]

    it "keeps internal command words apart from internal names" $ do
      let m = parseModule "t.lask" "internal command { \"helper\" } on e\ninternal x = 1"
      fmap moduleInternalCommands m `shouldBe` Right (Set.fromList ["helper"])
      fmap moduleInternal m `shouldBe` Right (Set.fromList ["x"])

    it "requires the braces around command words" $ do
      pModule "command \"go\" on e" `shouldSatisfy` isLeft
      pModule "import command \"go\" from \"tools\"" `shouldSatisfy` isLeft

    it "parses a re-export declaration (spec 5)" $
      pModule "export { a, b as c } from \"./lib.lask\""
        `shouldBe` Right
          [ DExportFrom
              [ImportSpec NoSpan "a" Nothing, ImportSpec NoSpan "b" (Just "c")]
              "./lib.lask"
          ]

    it "rejects the markers as ordinary names (spec 3.3)" $ do
      -- Reserved words since they became `Visibility` markers, so
      -- none of these is a declaration of a name any more.
      pModule "export = 1" `shouldSatisfy` isLeft
      pModule "internal(x) = x" `shouldSatisfy` isLeft
      pModule "internal: Number = 1" `shouldSatisfy` isLeft
      pModule "y = export" `shouldSatisfy` isLeft

    it "parses multiple declarations separated by newlines and semicolons" $
      pModule "a = 1; b = 2\nc = 3"
        `shouldBe` Right
          [DValue "a" Public Nothing (num 1), DValue "b" Public Nothing (num 2), DValue "c" Public Nothing (num 3)]

  describe "types" $ do
    it "parses nested generics with >> splitting" $
      pModule "xs: Array<Array<Number>> = []"
        `shouldBe` Right
          [DValue "xs" Public (Just (ty (SArray (ty (SArray (ty SNumber)))))) (ex (EArray []))]

    it "parses record types with identifier and string field names" $
      pModule "u: Record<name: String, \"X-Api-Key\": String> = u2"
        `shouldBe` Right
          [ DValue
              "u"
              Public
              (Just (ty (SRecord [fld "name" (ty SString), fld "X-Api-Key" (ty SString)])))
              (var "u2")
          ]

    it "parses the optional marker on a field name (spec 4.2)" $
      pModule "u: Record<a?: String, \"X-Key\"?: Number, c: Bool> = u2"
        `shouldBe` Right
          [ DValue
              "u"
              Public
              ( Just
                  ( ty
                      ( SRecord
                          [ (sp "a", True, ty SString),
                            (sp "X-Key", True, ty SNumber),
                            fld "c" (ty SBool)
                          ]
                      )
                  )
              )
              (var "u2")
          ]

    it "parses function types" $
      pModule "f: Function<Number, Number, Number> = add"
        `shouldBe` Right
          [DValue "f" Public (Just (ty (SFunction [ty SNumber, ty SNumber] (ty SNumber)))) (var "add")]

    it "parses Function<R> as a nullary function type" $
      pModule "f: Function<Number> = g"
        `shouldBe` Right [DValue "f" Public (Just (ty (SFunction [] (ty SNumber)))) (var "g")]

    it "parses type parameters on a function declaration (spec 4.2)" $
      pModule "first<T>(xs: Array<T>): T = xs[0]"
        `shouldBe` Right
          [ DFunction
              "first"
              [tparam "T"]
              [Param NoSpan (PPositional "xs" Public (Just (ty (SArray (ty (named Nothing "T"))))))]
              (Just (ty (named Nothing "T")))
              Nothing
              (ex (EIndex (var "xs") (num 0)))
          ]

    it "parses several type parameters" $
      pModule "pair<A, B>(a: A, b: B): A = a"
        `shouldBe` Right
          [ DFunction
              "pair"
              [tparam "A", tparam "B"]
              [ Param NoSpan (PPositional "a" Public (Just (ty (named Nothing "A")))),
                Param NoSpan (PPositional "b" Public (Just (ty (named Nothing "B"))))
              ]
              (Just (ty (named Nothing "A")))
              Nothing
              (var "a")
          ]

    it "parses an access constraint on a function, after its return type (spec 5)" $
      pModule "f(): String within { outbound: false } = \"x\""
        `shouldBe` Right
          [ DFunction
              "f"
              []
              []
              (Just (ty SString))
              (Just (AccessSpec NoSpan [(Spanned NoSpan "outbound", ex (EBool False))]))
              (ex (EString [TPChunk NoSpan "x"]))
          ]

    it "parses a module constraint, and keeps within usable as a name (spec 3.3, 5)" $
      pModule "within { volumes: false }\nwithin = 1\nwithin(x) = x"
        `shouldBe` Right
          [ DWithin (AccessSpec NoSpan [(Spanned NoSpan "volumes", ex (EBool False))]),
            DValue "within" Public Nothing (num 1),
            dfun "within" [Param NoSpan (PPositional "x" Public Nothing)] Nothing (var "x")
          ]

    it "parses an access declaration, and a constraint written by its name (spec 5)" $
      pModule "access Offline = { runs: false }\nwithin Offline\nf() within m.Offline = 1\naccess = 1\naccess(x) = x"
        `shouldBe` Right
          [ DAccess "Offline" (AccessSpec NoSpan [(Spanned NoSpan "runs", ex (EBool False))]),
            DWithin (AccessRef NoSpan Nothing "Offline"),
            DFunction "f" [] [] Nothing (Just (AccessRef NoSpan (Just "m") "Offline")) (num 1),
            DValue "access" Public Nothing (num 1),
            dfun "access" [Param NoSpan (PPositional "x" Public Nothing)] Nothing (var "x")
          ]

    it "parses a conjunction of access constraints, continued after a line-final & (spec 5)" $
      pModule "access Sealed = Offline & m.Contained\nf() within Sealed &\n  { files: \"ro\" } = 1"
        `shouldBe` Right
          [ DAccess "Sealed" (AccessAnd [AccessRef NoSpan Nothing "Offline", AccessRef NoSpan (Just "m") "Contained"]),
            DFunction "f" [] [] Nothing (Just (AccessAnd [AccessRef NoSpan Nothing "Sealed", AccessSpec NoSpan [(Spanned NoSpan "files", ex (EString [TPChunk NoSpan "ro"]))]])) (num 1)
          ]

    it "parses a class and an instance, whose members are newline-terminated (spec 4.6)" $ do
      let pa n t = Param NoSpan (PPositional n Public (Just t))
          tT = ty (SNamed Nothing "T" [])
      pModule "class ord<T: comparable> {\n  compare(a: T, b: T): Number\n  lt(a: T, b: T): Bool = true\n}\ninstance m.ord<Number> {\n  compare(a, b) = 0\n}"
        `shouldBe` Right
          [ DClass
              "ord"
              (TypeParam (Spanned NoSpan "T") (Just (SBoundNamed (Spanned NoSpan "comparable"))))
              [ ClassMethod NoSpan (Spanned NoSpan "compare") [pa "a" tT, pa "b" tT] (ty SNumber) Nothing Nothing,
                ClassMethod NoSpan (Spanned NoSpan "lt") [pa "a" tT, pa "b" tT] (ty SBool) (Just (ex (EBool True))) Nothing
              ],
            DInstance
              []
              (Just (Spanned NoSpan "m"))
              (Spanned NoSpan "ord")
              (ty SNumber)
              [ Decl NoSpan (dfun "compare" [Param NoSpan (PPositional "a" Public Nothing), Param NoSpan (PPositional "b" Public Nothing)] Nothing (num 0))
              ]
          ]

    it "parses a method written as a value, as the signature its function type gives (spec 4.6)" $ do
      let tT = ty (SNamed Nothing "T" [])
          fT = ty (SFunction [tT] tT)
          p1 = Param NoSpan (PPositional (methodParamName 1) Public (Just tT))
          applied e = ex (ECall e [Arg NoSpan (APos (var (methodParamName 1)))])
          compose = ex (EBin OpCompR (var "f") (var "f"))
      pModule "class c<T> {\n  f: Function<T, T>\n  g: Function<T, T> = f >> f\n}"
        `shouldBe` Right
          [ DClass
              "c"
              (TypeParam (Spanned NoSpan "T") Nothing)
              [ ClassMethod NoSpan (Spanned NoSpan "f") [p1] tT Nothing (Just (fT, Nothing)),
                ClassMethod NoSpan (Spanned NoSpan "g") [p1] tT (Just (applied compose)) (Just (fT, Just compose))
              ]
          ]

    it "parses an access constraint on a value declaration (spec 5)" $
      pModule "f: Number within { outbound: false } = 1"
        `shouldBe` Right
          [DValueW "f" Public (Just (ty SNumber)) (Just (AccessSpec NoSpan [(Spanned NoSpan "outbound", ex (EBool False))])) (num 1)]

    it "keeps class and instance usable as names, and gives an instance no marker (spec 3.3, 4.6)" $ do
      pModule "class = 1\ninstance(x) = x"
        `shouldBe` Right
          [ DValue "class" Public Nothing (num 1),
            dfun "instance" [Param NoSpan (PPositional "x" Public Nothing)] Nothing (var "x")
          ]
      pModule "export instance ord<Number> {}" `shouldSatisfy` isLeft
      pModule "internal instance ord<Number> {}" `shouldSatisfy` isLeft

    it "parses the type parameters of a parametric instance, and keeps instance<T>(...) a function (spec 4.6)" $ do
      pModule "instance<T: orderable> orderable<Array<T>> {}"
        `shouldBe` Right
          [ DInstance
              [TypeParam (Spanned NoSpan "T") (Just (SBoundNamed (Spanned NoSpan "orderable")))]
              Nothing
              (Spanned NoSpan "orderable")
              (ty (SArray (ty (SNamed Nothing "T" []))))
              []
          ]
      pModule "instance<T>(x: T): T = x"
        `shouldBe` Right
          [DFunction "instance" [TypeParam (Spanned NoSpan "T") Nothing] [Param NoSpan (PPositional "x" Public (Just (ty (SNamed Nothing "T" []))))] (Just (ty (SNamed Nothing "T" []))) Nothing (var "x")]

    it "parses bounds joined with + (spec 4.2)" $
      pModule "f<T: orderable + m.ord>(x: T) = x"
        `shouldBe` Right
          [DFunction "f" [TypeParam (Spanned NoSpan "T") (Just (SBoundAll [SBoundNamed (Spanned NoSpan "orderable"), SBoundQualified (Spanned NoSpan "m") (Spanned NoSpan "ord")]))] [Param NoSpan (PPositional "x" Public (Just (ty (SNamed Nothing "T" []))))] Nothing Nothing (var "x")]

    it "parses a bound that names a class through a namespace" $
      pModule "f<T: m.ord>(x: T) = x"
        `shouldBe` Right
          [DFunction "f" [TypeParam (Spanned NoSpan "T") (Just (SBoundQualified (Spanned NoSpan "m") (Spanned NoSpan "ord")))] [Param NoSpan (PPositional "x" Public (Just (ty (SNamed Nothing "T" []))))] Nothing Nothing (var "x")]

    it "parses type parameters on a type alias, and arguments on a reference" $ do
      pModule "type Pair<A, B> = Record<first: A, second: B>"
        `shouldBe` Right
          [ DTypeAlias
              "Pair"
              [tparam "A", tparam "B"]
              (ty (SRecord [fld "first" (ty (named Nothing "A")), fld "second" (ty (named Nothing "B"))]))
          ]
      pModule "p: Pair<Number, String> = x"
        `shouldBe` Right
          [ DValue
              "p"
              Public
              (Just (ty (SNamed Nothing "Pair" [ty SNumber, ty SString])))
              (var "x")
          ]

    it "parses bounds on type parameters: named, and a type (spec 4.2)" $ do
      pModule "largest<T: orderable>(xs: Array<T>): T = xs[0]"
        `shouldBe` Right
          [ DFunction
              "largest"
              [TypeParam (Spanned NoSpan "T") (Just (SBoundNamed (Spanned NoSpan "orderable")))]
              [Param NoSpan (PPositional "xs" Public (Just (ty (SArray (ty (named Nothing "T"))))))]
              (Just (ty (named Nothing "T")))
              Nothing
              (ex (EIndex (var "xs") (num 0)))
          ]
      pModule "type Box<K: Number | String, V> = Map<String, V>"
        `shouldBe` Right
          [ DTypeAlias
              "Box"
              [ TypeParam (Spanned NoSpan "K") (Just (SBoundType (ty (SUnion [ty SNumber, ty SString])))),
                tparam "V"
              ]
              (ty (SMap (ty SString) (ty (named Nothing "V"))))
          ]

    it "parses a union type (spec 4.2)" $
      pModule "f: String | Null = g"
        `shouldBe` Right
          [DValue "f" Public (Just (ty (SUnion [ty SString, ty SNull]))) (var "g")]

    it "parses a union inside a type argument" $
      pModule "xs: Array<String | Null> = g"
        `shouldBe` Right
          [ DValue
              "xs"
              Public
              (Just (ty (SArray (ty (SUnion [ty SString, ty SNull])))))
              (var "g")
          ]

    it "parses a union as the last argument of a function type" $
      pModule "f: Function<String, String | Null> = g"
        `shouldBe` Right
          [ DValue
              "f"
              Public
              (Just (ty (SFunction [ty SString] (ty (SUnion [ty SString, ty SNull])))))
              (var "g")
          ]

    it "keeps | and || apart" $
      pModule "b = x || y"
        `shouldBe` Right [DValue "b" Public Nothing (ex (EBin OpOr (var "x") (var "y")))]

    it "parses >= splitting after a generic type" $
      pModule "m: Map<String, String>= x" `shouldBe` Right [DValue "m" Public (Just (ty (SMap (ty SString) (ty SString)))) (var "x")]

    it "rejects a map with one type argument, naming the key type it wants" $
      case pModule "m: Map<Number> = x" of
        Left e -> e `shouldSatisfy` isInfixOf "write Map<String, T>"
        Right _ -> expectationFailure "parsed Map<Number>"

    it "parses a bare named type" $
      pModule "u: Config = 1" `shouldBe` Right [DValue "u" Public (Just (ty (named Nothing "Config"))) (num 1)]

    it "parses a namespace-qualified named type (spec 4.2 QualifiedNamedType)" $
      pModule "u: tf.TfOutputs = 1"
        `shouldBe` Right [DValue "u" Public (Just (ty (named (Just "tf") "TfOutputs"))) (num 1)]

    it "parses a namespace-qualified type nested inside a generic" $
      pModule "xs: Array<tf.TfOutputs> = []"
        `shouldBe` Right
          [DValue "xs" Public (Just (ty (SArray (ty (named (Just "tf") "TfOutputs"))))) (ex (EArray []))]

  describe "refinements (spec 4.7)" $ do
    let pos = ty . SRefined Proved (ty SNumber)
        ass = ty . SRefined Assumed (ty SNumber)
        gt0 = ex (EBin OpGt (var "it") (num 0))
    it "reads where as a proved refinement and where!! as an assumed one in a type alias" $ do
      pModule "type Pos = Number where it > 0"
        `shouldBe` Right [dalias "Pos" (pos gt0)]
      pModule "type Pos = Number where!! it > 0"
        `shouldBe` Right [dalias "Pos" (ass gt0)]

    it "reads where!! on a value's annotation" $
      pModule "a: Number where!! it > 0 = 1"
        `shouldBe` Right [DValue "a" Public (Just (ass gt0)) (num 1)]

    it "reads where!! on a parameter and on a result" $
      pModule "f(x: Number where!! it > 0): Number where it > 0 = x"
        `shouldBe` Right
          [dfun "f" [Param NoSpan (PPositional "x" Public (Just (ass gt0)))] (Just (pos gt0)) (var "x")]

    it "reads where!! on a keyword parameter, before its default" $
      pModule "f(--n: Number where!! it > 0 = 1) = n"
        `shouldBe` Right
          [dfun "f" [Param NoSpan (PKeyword "n" Public (Just (ass gt0)) (Just (num 1)))] Nothing (var "n")]

    it "reads where!! on a bind statement" $ do
      pExpr "do { a: Number where!! it > 0 = 1; a }"
        `shouldBe` Right (EDo (block [SBind "a" Public (Just (ass gt0)) (num 1), SExpr (var "a")]))
      pExpr "do { a: Number where it > 0 = 1; a }"
        `shouldBe` Right (EDo (block [SBind "a" Public (Just (pos gt0)) (num 1), SExpr (var "a")]))

    it "reads where !! with a space as where!!, since !! is one token wherever it stands" $
      pModule "type Pos = Number where !! it > 0"
        `shouldBe` Right [dalias "Pos" (ass gt0)]

    -- A predicate that begins with a double negation, !!p, is read as
    -- the assumed marker followed by p: the lexer makes !! one token
    -- (spec 6.10), so a proved refinement that wants it writes ! (!p).
    it "reads a predicate beginning with !! as the assumed marker" $ do
      pModule "type T = Bool where !!it"
        `shouldBe` Right [dalias "T" (ty (SRefined Assumed (ty SBool) (var "it")))]
      pModule "type T = Bool where !(!it)"
        `shouldBe` Right [dalias "T" (ty (SRefined Proved (ty SBool) (ex (ENot (ex (ENot (var "it")))))))]

    it "reads where!! across a line break before or after it" $ do
      pModule "type Pos = Number\n  where!! it > 0"
        `shouldBe` Right [dalias "Pos" (ass gt0)]
      pModule "type Pos = Number where!!\n  it > 0"
        `shouldBe` Right [dalias "Pos" (ass gt0)]

    it "keeps a value named where, secret or not, on the line after a type" $ do
      pModule "a: Number = 1\nwhere = 2"
        `shouldBe` Right [DValue "a" Public (Just (ty SNumber)) (num 1), DValue "where" Public Nothing (num 2)]
      pModule "type N = Number\nwhere: Number = 2"
        `shouldBe` Right [dalias "N" (ty SNumber), DValue "where" Public (Just (ty SNumber)) (num 2)]
      pModule "type N = Number\nwhere!! = 2"
        `shouldBe` Right [dalias "N" (ty SNumber), DValue "where" Secret Nothing (num 2)]

  describe "expressions" $ do
    it "parses operator precedence: * over +" $
      pExpr "1 + 2 * 3"
        `shouldBe` Right (EBin OpAdd (num 1) (ex (EBin OpMul (num 2) (num 3))))

    it "parses comparison below arithmetic" $
      pExpr "1 + 2 == 3"
        `shouldBe` Right (EBin OpEq (ex (EBin OpAdd (num 1) (num 2))) (num 3))

    it "parses && above || (spec 6.2)" $ do
      pExpr "a || b && c"
        `shouldBe` Right (EBin OpOr (var "a") (ex (EBin OpAnd (var "b") (var "c"))))
      pExpr "a && b || c"
        `shouldBe` Right (EBin OpOr (ex (EBin OpAnd (var "a") (var "b"))) (var "c"))

    it "parses unary minus tightest" $ do
      pExpr "-a * b"
        `shouldBe` Right (EBin OpMul (ex (ENeg (var "a"))) (var "b"))
      pExpr "a - -b"
        `shouldBe` Right (EBin OpSub (var "a") (ex (ENeg (var "b"))))

    it "parses pipes at the lowest precedence" $
      pExpr "a && b |> f"
        `shouldBe` Right (EBin OpPipeR (ex (EBin OpAnd (var "a") (var "b"))) (var "f"))

    it "associates |> and >> to the left, <| and << to the right (spec 6.2)" $ do
      pExpr "x |> f |> g"
        `shouldBe` Right (EBin OpPipeR (ex (EBin OpPipeR (var "x") (var "f"))) (var "g"))
      pExpr "f <| g <| x"
        `shouldBe` Right (EBin OpPipeL (var "f") (ex (EBin OpPipeL (var "g") (var "x"))))
      pExpr "f >> g >> h"
        `shouldBe` Right (EBin OpCompR (ex (EBin OpCompR (var "f") (var "g"))) (var "h"))
      pExpr "f << g << h"
        `shouldBe` Right (EBin OpCompL (var "f") (ex (EBin OpCompL (var "g") (var "h"))))

    it "binds composition tighter than application (spec 6.2)" $ do
      pExpr "xs |> f >> g"
        `shouldBe` Right (EBin OpPipeR (var "xs") (ex (EBin OpCompR (var "f") (var "g"))))
      pExpr "f << g <| x"
        `shouldBe` Right (EBin OpPipeL (ex (EBin OpCompL (var "f") (var "g"))) (var "x"))
      pExpr "a || b >> f"
        `shouldBe` Right (EBin OpCompR (ex (EBin OpOr (var "a") (var "b"))) (var "f"))

    it "rejects mixing an operator with its twin unparenthesized (spec 6.2)" $ do
      pExpr "x |> f <| y" `shouldSatisfy` isLeft
      pExpr "f <| x |> g" `shouldSatisfy` isLeft
      pExpr "f >> g << h" `shouldSatisfy` isLeft
      pExpr "(x |> f) <| y" `shouldSatisfy` isRight
      pExpr "x |> (f <| y)" `shouldSatisfy` isRight
      pExpr "f >> g |> h << k" `shouldSatisfy` isRight

    it "parses the conditional operator below pipes (spec 6.2)" $
      pExpr "a |> f ? b : c"
        `shouldBe` Right (ECond (ex (EBin OpPipeR (var "a") (var "f"))) (var "b") (var "c"))

    it "parses the branches of the conditional as whole expressions" $
      pExpr "c ? a || b : xs |> f"
        `shouldBe` Right (ECond (var "c") (ex (EBin OpOr (var "a") (var "b"))) (ex (EBin OpPipeR (var "xs") (var "f"))))

    it "associates the conditional to the right" $
      pExpr "a ? 1 : b ? 2 : 3"
        `shouldBe` Right (ECond (var "a") (num 1) (ex (ECond (var "b") (num 2) (num 3))))

    it "parses a conditional in the then branch without parentheses" $
      pExpr "a ? b ? 1 : 2 : 3"
        `shouldBe` Right (ECond (var "a") (ex (ECond (var "b") (num 1) (num 2))) (num 3))

    it "requires the : of a conditional" $
      pModule "x = c ? 1" `shouldSatisfy` isLeft

    it "parses unary not tightest" $
      pExpr "!a && b"
        `shouldBe` Right (EBin OpAnd (ex (ENot (var "a"))) (var "b"))

    it "parses calls with positional and keyword arguments" $
      pExpr "f(1, c = 3)"
        `shouldBe` Right (ECall (var "f") [posArg (num 1), kwArg "c" (num 3)])

    it "parses accessor chains" $
      pExpr "a.b[0].c"
        `shouldBe` Right
          (EDot (ex (EIndex (ex (EDot (var "a") (sp "b"))) (num 0))) (sp "c"))

    it "parses lambdas" $
      pExpr "\\(x: Number): Number -> x + 1"
        `shouldBe` Right
          ( ELambda
              []
              [Param NoSpan (PPositional "x" Public (Just (ty SNumber)))]
              (Just (ty SNumber))
              (ex (EBin OpAdd (var "x") (num 1)))
          )

    it "parses the type parameters of a lambda (spec 6.1)" $
      pExpr "\\<T, U: orderable>(x: T): T -> x"
        `shouldBe` Right
          ( ELambda
              [tparam "T", TypeParam (Spanned NoSpan "U") (Just (SBoundNamed (Spanned NoSpan "orderable")))]
              [Param NoSpan (PPositional "x" Public (Just (ty (SNamed Nothing "T" []))))]
              (Just (ty (SNamed Nothing "T" [])))
              (var "x")
          )

    it "parses string interpolation" $
      pExpr "\"v=#{x + 1}\""
        `shouldBe` Right
          (EString [TPChunk NoSpan "v=", TPInterp (ex (EBin OpAdd (var "x") (num 1)))])

    it "parses object literals" $
      pExpr "{name: \"alice\", age: 20}"
        `shouldBe` Right (EObject [(sp "name", str "alice"), (sp "age", num 20)])

    it "parses async and await" $
      pExpr "await f(1)"
        `shouldBe` Right (EAwait (ex (ECall (var "f") [posArg (num 1)])))

    it "await binds tighter than pipes" $
      pExpr "await h |> f"
        `shouldBe` Right (EBin OpPipeR (ex (EAwait (var "h"))) (var "f"))

  describe "environment expressions" $ do
    it "parses bare environment heads" $
      pExpr "#local" `shouldBe` Right (EEnv "local" Nothing Nothing)

    it "parses docker image sugar heads" $
      pExpr "#alpine:3.12" `shouldBe` Right (EEnv "alpine:3.12" Nothing Nothing)

    it "parses run options in braces" $
      pExpr "#alpine:3.12{memory: \"4g\"}"
        `shouldBe` Right
          (EEnv "alpine:3.12" Nothing (Just [kwArg "memory" (str "4g")]))

    it "parses a recipe head" $
      pExpr "#./infra/Dockerfile(context = \".\")"
        `shouldBe` Right (EEnv "./infra/Dockerfile" (Just [kwArg "context" (str ".")]) Nothing)

    it "parses run options in braces after the head" $
      pExpr "#alpine:3.12(platform = \"linux/amd64\"){memory: \"4g\"}"
        `shouldBe` Right
          (EEnv "alpine:3.12" (Just [kwArg "platform" (str "linux/amd64")]) (Just [kwArg "memory" (str "4g")]))

    it "does not attach spaced braces as run options" $
      pExpr "#alpine:3.12 {memory: \"4g\"}" `shouldSatisfy` isLeft

    it "does not attach a spaced ( as constructor arguments" $
      pExpr "#local (1)" `shouldSatisfy` isRight
    -- parsed as a call of the environment value; rejected later by the type checker

  describe "command expressions" $ do
    it "parses commands with environment and interpolation" $
      pExpr "$[#alpine:3.12] echo #{msg}"
        `shouldBe` Right
          ( ECommand
              StreamOut
              (Just (ex (EEnv "alpine:3.12" Nothing Nothing)))
              [TPChunk NoSpan "echo ", TPInterp (var "msg")]
          )

    it "parses a hole the shell parses (spec 6.6)" $
      pExpr "$[#local] go build #!{flags}"
        `shouldBe` Right
          ( ECommand
              StreamOut
              (Just (ex (EEnv "local" Nothing Nothing)))
              [TPChunk NoSpan "go build ", TPRaw (var "flags")]
          )

    it "parses stream selectors" $
      pExpr "$*[#local] ls"
        `shouldBe` Right (ECommand StreamAll (Just (ex (EEnv "local" Nothing Nothing))) [TPChunk NoSpan "ls"])

    it "parses a braced command, which the expression goes on after (spec 6.6)" $
      pExpr "$[#local]{uname -s} |> trim"
        `shouldBe` Right
          ( EBin
              OpPipeR
              (ex (ECommand StreamOut (Just (ex (EEnv "local" Nothing Nothing))) [TPChunk NoSpan "uname -s"]))
              (ex (EVar "trim"))
          )

    it "parses a braced command inside a call" $
      pExpr "f(${ls}, 1)" `shouldSatisfy` isRight

  describe "do blocks and statements" $ do
    it "parses do blocks with binds and trailing expression" $
      pExpr "do {\n  a = 1\n  a\n}"
        `shouldBe` Right (EDo (block [SBind "a" Public Nothing (num 1), SExpr (var "a")]))

    it "parses a function declared in a block, and a call statement beside it (spec 6.5)" $
      pExpr "do {\n  g(x) = x\n  g(1)\n}"
        `shouldBe` Right
          ( EDo
              ( block
                  [ SFunDecl "g" [] [Param NoSpan (PPositional "x" Public Nothing)] Nothing (var "x"),
                    SExpr (ex (ECall (var "g") [Arg NoSpan (APos (num 1))]))
                  ]
              )
          )

    it "parses semicolon-separated statements" $
      pExpr "do { a = 1; a }"
        `shouldBe` Right (EDo (block [SBind "a" Public Nothing (num 1), SExpr (var "a")]))

    it "parses the !! secret marker on a bind statement (spec 6.10)" $
      pExpr "do { a!! = \"s\"; a }"
        `shouldBe` Right (EDo (block [SBind "a" Secret Nothing (str "s"), SExpr (var "a")]))

    it "parses a type annotation on a bind statement (spec 6.5)" $
      pExpr "do { a: Number = 1; a }"
        `shouldBe` Right
          (EDo (block [SBind "a" Public (Just (ty SNumber)) (num 1), SExpr (var "a")]))

    it "parses a union annotation on a bind statement" $
      pExpr "do { a: String | Null = null; a }"
        `shouldBe` Right
          ( EDo
              ( block
                  [ SBind "a" Public (Just (ty (SUnion [ty SString, ty SNull]))) (ex ENull),
                    SExpr (var "a")
                  ]
              )
          )

    it "parses the !! marker before the annotation, as a ValueDecl does" $
      pExpr "do { a!!: String = \"s\"; a }"
        `shouldBe` Right
          (EDo (block [SBind "a" Secret (Just (ty SString)) (str "s"), SExpr (var "a")]))

    it "parses empty do blocks" $
      pExpr "do {}" `shouldBe` Right (EDo (block []))

    it "parses an if without else as an expression statement" $
      pExpr "do { if (c) { 1 }; 2 }"
        `shouldBe` Right (EDo (block [SExpr (ex (EIf (var "c") (block [SExpr (num 1)]) Nothing)), SExpr (num 2)]))

    it "parses statement-position if-else as an expression statement" $
      pExpr "do { if (c) { 1 } else { 2 } }"
        `shouldBe` Right
          (EDo (block [SExpr (ex (EIf (var "c") (block [SExpr (num 1)]) (Just (block [SExpr (num 2)]))))]))

    it "parses an if without else in expression position" $
      pModule "x = if (c) { 1 }" `shouldSatisfy` isRight

    it "keeps an else arm after an if without else in a case arm" $
      pExpr "case (x) {\n  1 -> if (c) { 2 }\n  else -> 3\n}"
        `shouldBe` Right (ECase (Just (var "x")) [carm [num 1] (ex (EIf (var "c") (block [SExpr (num 2)]) Nothing)), celse (num 3)])

    it "rejects return, which Lask does not have" $
      pExpr "do { return 1 }" `shouldSatisfy` isLeft

    it "parses if-else chains applied in larger expressions" $
      pExpr "do { if (c) { 1 } else { 2 } |> f }" `shouldSatisfy` isRight

  describe "control expressions" $ do
    it "parses for expressions" $
      pExpr "for (x : xs) { concat(\"item:\", x) }"
        `shouldBe` Right
          ( EFor
              (sp "x")
              (var "xs")
              (block [SExpr (ex (ECall (var "concat") [posArg (str "item:"), posArg (var "x")]))])
          )

    it "parses case expressions with a scrutinee (spec 6.4)" $
      pExpr "case (x) {\n  \"a\" -> 1\n  else -> 2\n}"
        `shouldBe` Right (ECase (Just (var "x")) [carm [str "a"] (num 1), celse (num 2)])

    it "parses several heads in one arm" $
      pExpr "case (x) {\n  \"a\", \"b\" -> 1\n  else -> 2\n}"
        `shouldBe` Right (ECase (Just (var "x")) [carm [str "a", str "b"] (num 1), celse (num 2)])

    it "parses type heads (spec 6.4)" $
      pExpr "case (x) {\n  Null -> 1\n  else -> 2\n}"
        `shouldBe` Right (ECase (Just (var "x")) [tarm [SNull] (num 1), celse (num 2)])

    it "parses several type heads in one arm" $
      pExpr "case (x) {\n  Number, String -> 1\n  else -> 2\n}"
        `shouldBe` Right
          (ECase (Just (var "x")) [tarm [SNumber, SString] (num 1), celse (num 2)])

    it "parses a composite type head" $
      pExpr "case (x) {\n  Array<String> -> 1\n  else -> 2\n}"
        `shouldBe` Right
          (ECase (Just (var "x")) [tarm [SArray (ty SString)] (num 1), celse (num 2)])

    it "parses the condition form without a scrutinee" $
      pExpr "case {\n  c -> 1\n  else -> 2\n}"
        `shouldBe` Right (ECase Nothing [carm [var "c"] (num 1), celse (num 2)])

    it "parses semicolon-separated arms" $
      pExpr "case (x) { 1 -> \"a\"; else -> \"b\" }"
        `shouldBe` Right (ECase (Just (var "x")) [carm [num 1] (str "a"), celse (str "b")])

    it "parses a do block as an arm body" $
      pExpr "case (x) {\n  1 -> do { a = 1; a }\n  else -> 2\n}"
        `shouldBe` Right
          ( ECase
              (Just (var "x"))
              [ carm [num 1] (ex (EDo (block [SBind "a" Public Nothing (num 1), SExpr (var "a")]))),
                celse (num 2)
              ]
          )

    it "reads an else on its own line as the else arm, not as an if branch" $
      pExpr "case (x) {\n  1 -> if (c) { 1 } else { 2 }\n  else -> 3\n}"
        `shouldBe` Right
          ( ECase
              (Just (var "x"))
              [ carm [num 1] (ex (EIf (var "c") (block [SExpr (num 1)]) (Just (block [SExpr (num 2)])))),
                celse (num 3)
              ]
          )

    it "lets an arm body's if put its else block on the next line" $
      pExpr "case (x) {\n  1 -> if (c) { 1 }\n  else { 2 }\n  else -> 3\n}"
        `shouldBe` Right
          ( ECase
              (Just (var "x"))
              [ carm [num 1] (ex (EIf (var "c") (block [SExpr (num 1)]) (Just (block [SExpr (num 2)])))),
                celse (num 3)
              ]
          )

    it "parses an empty case (the else arm is required later, in elaboration)" $
      pExpr "case (x) { }" `shouldBe` Right (ECase (Just (var "x")) [])

    it "rejects an arm without a body" $
      pModule "x = case (a) { 1 -> }" `shouldSatisfy` isLeft

    it "parses try-catch-finally" $
      pExpr "try { a } catch (e) { b } finally { c }"
        `shouldBe` Right
          ( ETry
              (block [SExpr (var "a")])
              (Just (sp "e", block [SExpr (var "b")]))
              (Just (block [SExpr (var "c")]))
          )

    it "parses try-finally without catch" $
      pExpr "try { a } finally { c }"
        `shouldBe` Right (ETry (block [SExpr (var "a")]) Nothing (Just (block [SExpr (var "c")])))

    it "rejects try without catch or finally" $
      pModule "x = try { a }" `shouldSatisfy` isLeft

  describe "spec 16 style programs" $ do
    it "parses the minimal program (16.1)" $
      pModule "hello() = \"hello, lask\""
        `shouldBe` Right [dfun "hello" [] Nothing (str "hello, lask")]

    it "parses a multi-line procedural function (16.5 style)" $
      pModule
        ( "publish(tag: String): String = do {\n"
            <> "  if (tag == \"\") { fail(error(2, \"no tag\")) }\n"
            <> "  r = $*[#local] ./release.sh #{tag}\n"
            <> "  r.code != 0 ? r.stderr : \"released\"\n"
            <> "}"
        )
        `shouldSatisfy` isRight

  -- A command runs to the end of its line (spec 6.6), so one inside a
  -- call takes the call's ")" with it.
  describe "commands inside brackets" $ do
    let notes src = either (concatMap (map T.unpack . diagNotes)) (const []) (parseModule "test.lask" src)
    it "names the command that took a closing bracket" $
      notes "f() = length($[#local] ls)\n"
        `shouldSatisfy` any (isInfixOf "the command on line 1 runs to the end of its line, so its closing ')'")
    it "suggests the braced form" $
      notes "f() = length($[#local] ls)\n"
        `shouldSatisfy` any (isInfixOf "close it with braces: ${ ... }")
    it "says nothing about a braced command inside brackets" $
      notes "f() = length($[#local]{ls})\n" `shouldBe` []
    it "says nothing about a command whose brackets balance" $
      notes "f() = do {\n  x = $[#local] echo '(' \")\" $(date)\n  x +\n}\n" `shouldBe` []
