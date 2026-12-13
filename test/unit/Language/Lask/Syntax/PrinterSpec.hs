{-# LANGUAGE OverloadedStrings #-}

module Language.Lask.Syntax.PrinterSpec (spec) where

import Command.Lask.Fmt (laskFilesUnder)
import Control.Monad (forM_)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Language.Lask.Syntax.Printer (FormatError (..), formatSource)
import Test.Hspec

fmt :: [Text] -> Either FormatError Text
fmt = formatSource "test.lask" . T.unlines

-- | The source is formatted to @expected@, which is formatted already.
formatsTo :: [Text] -> [Text] -> Expectation
formatsTo src expected = do
  fmt src `shouldBe` Right (T.unlines expected)
  fmt expected `shouldBe` Right (T.unlines expected)

-- | The source is formatted already.
unchanged :: [Text] -> Expectation
unchanged src = src `formatsTo` src

spec :: Spec
spec = do
  describe "spacing" $ do
    it "normalizes the space between tokens" $
      [ "f(  x :String,--y:Number=1 ):String=x",
        "z=[1,2 ,3]",
        "r : Record<a:String, b ? :Number> = {a:\"x\" , \"b-c\" : 2}"
      ]
        `formatsTo` [ "f(x: String, --y: Number = 1): String = x",
                      "z = [1, 2, 3]",
                      "r: Record<a: String, b?: Number> = { a: \"x\", \"b-c\": 2 }"
                    ]

    it "keeps unary minus apart from a minus it applies to" $
      ["a=-1", "b=- -1", "c=1- -x", "d=-(1+2)"]
        `formatsTo` ["a = -1", "b = - -1", "c = 1 - -x", "d = -(1 + 2)"]

    it "pads the braces of record literals, imports, command words and environment options" $
      [ "import {a,b as c} from \"./lib\"",
        "command {\"go\"} on #golang:1.25{env:{}}",
        "o = {k:1}"
      ]
        `formatsTo` [ "import { a, b as c } from \"./lib\"",
                      "command { \"go\" } on #golang:1.25{ env: {} }",
                      "o = { k: 1 }"
                    ]

    it "keeps the export and internal markers" $
      unchanged
        [ "export x = 1",
          "internal y = 2",
          "internal command { \"go\" } on #local",
          "export command { \"npm\" } on #local",
          "export { a } from \"./lib\""
        ]

    it "puts each member of a class and an instance on its own line (spec 4.6)" $
      [ "class ord<T:comparable> {",
        "  compare(a:T, b:T):Number",
        "  lt(a:T,b:T):Bool=compare(a,b)<0",
        "}",
        "instance ord<Number> { compare(a,b)=a-b }",
        "f<T:m.ord>(x:T)=x"
      ]
        `formatsTo` [ "class ord<T: comparable> {",
                      "  compare(a: T, b: T): Number",
                      "  lt(a: T, b: T): Bool = compare(a, b) < 0",
                      "}",
                      "instance ord<Number> {",
                      "  compare(a, b) = a - b",
                      "}",
                      "f<T: m.ord>(x: T) = x"
                    ]

    it "keeps the type parameters of a parametric instance (spec 4.6)" $
      ["instance<T:orderable> orderable<Array<T>> { compare(a,b)=0 }"]
        `formatsTo` [ "instance<T: orderable> orderable<Array<T>> {",
                      "  compare(a, b) = 0",
                      "}"
                    ]

    it "keeps the type parameters of a lambda (spec 6.1)" $
      ["ident = \\<T>(x:T):T->x"] `formatsTo` ["ident = \\<T>(x: T): T -> x"]

    it "keeps how literals are spelt" $
      unchanged ["x = ['raw \\n', \"a\\tb #{1.50}\", 1.50, 007]"]

    it "keeps parentheses, and never writes !! for two !" $
      [ "a = (1 + 2) * ((3))",
        "b = ! !true",
        "c = (f)(1).x"
      ]
        `formatsTo` [ "a = (1 + 2) * ((3))",
                      "b = ! !true",
                      "c = (f)(1).x"
                    ]

  describe "line breaks" $ do
    it "puts every statement of a block on its own line" $
      ["f() = do { a = 1; b = 2;  a }"]
        `formatsTo` ["f() = do {", "  a = 1", "  b = 2", "  a", "}"]

    it "keeps a one-statement block on one line when the source does" $
      unchanged ["f(x: Bool) = if (x) { 1 } else { 2 }"]

    it "joins else, catch and finally to the closing brace" $
      [ "f(x: Bool) = if (x) {",
        "  1",
        "}",
        "else {",
        "  2",
        "}"
      ]
        `formatsTo` ["f(x: Bool) = if (x) {", "  1", "} else {", "  2", "}"]

    it "breaks a refinement before and after its where where the source does" $ do
      unchanged
        [ "type Config = Record<kind: String, path: String>",
          "  where it.kind == \"file\"",
          "    && length(it.path) > 0",
          "type Positive = Number where",
          "  it > 0",
          "type Small = Number where it < 10"
        ]
      ["type Small = Number", "    where   it < 10"] `formatsTo` ["type Small = Number", "  where it < 10"]

    it "keeps where!! and breaks an assumed refinement where the source does" $ do
      unchanged
        [ "type Config = Record<kind: String, path: String>",
          "  where!! it.kind == \"file\"",
          "    && length(it.path) > 0",
          "type Positive = Number where!!",
          "  it > 0",
          "type Small = Number where!! it < 10",
          "f(x: Number where!! it > 0, --n: Number where!! it > 1 = 2): Number where!! it > 0 = x"
        ]
      ["type Small = Number", "    where!!   it < 10"] `formatsTo` ["type Small = Number", "  where!! it < 10"]

    it "writes where !! with a space as where!!" $
      ["type Small = Number where !! it < 10"] `formatsTo` ["type Small = Number where!! it < 10"]

    it "breaks a list where the source breaks it" $
      unchanged
        [ "x = run(image,",
          "  env = {},",
          "  init = true",
          ")",
          "y = [",
          "  1, 2,",
          "  3",
          "]",
          "z = f(1, do {",
          "  2",
          "})"
        ]

    it "indents a list's items" $
      [ "x = [",
        "1,",
        "        2]"
      ]
        `formatsTo` ["x = [", "  1,", "  2]"]

    it "keeps a break after = and around an operator" $
      unchanged
        [ "x =",
          "  1",
          "y = a",
          "  |> b",
          "  |> c",
          "z(): String =",
          "  a",
          "  |> b",
          "w = c",
          "  ? 1",
          "  : 2"
        ]

    it "leaves a pipeline that starts a statement where it starts" $
      unchanged
        [ "f() = do {",
          "  xs",
          "  |> sort",
          "  |> \\(ys: Array<String>) -> map(ys, g)",
          "  |> unique",
          "}"
        ]

    it "keeps one blank line of several" $
      ["a = 1", "", "", "", "b = 2", "c = 3"] `formatsTo` ["a = 1", "", "b = 2", "c = 3"]

    it "keeps the case arms the source lines up lined up, and lines up no others" $ do
      unchanged
        [ "f(x: Any) = case (x) {",
          "  Null   -> 1",
          "  String -> 2",
          "  else   -> 3",
          "}"
        ]
      formatsTo
        [ "f(x: Any) = case (x) {",
          "  Null -> 1",
          "  String  -> 2",
          "}"
        ]
        ["f(x: Any) = case (x) {", "  Null -> 1", "  String -> 2", "}"]

  describe "comments" $ do
    it "keeps comments above and beside declarations, statements and items" $
      unchanged
        [ "// header",
          "",
          "// doc",
          "// @param x  the x",
          "f(x: Number) = do { // the body",
          "  // before",
          "  y = x // beside",
          "  /* block */",
          "  [",
          "    1, // one",
          "    2  // two",
          "    // the end",
          "  ]",
          "}",
          "// trailing"
        ]

    it "keeps the space before a comment that ends a line" $
      unchanged
        [ "f() = do {",
          "  a = 1      // one",
          "  bb = 22    // two",
          "  a",
          "}"
        ]

    it "copies an item whose comment has no place of its own as written" $
      [ "x  = // why",
        "    1",
        "y  =  2"
      ]
        `formatsTo` ["x  = // why", "    1", "y = 2"]

  describe "commands" $ do
    it "copies the command string as written" $
      unchanged ["f() = $[#local]   echo  'a  b'   #{1}  // not a comment"]

    it "formats the environment of a command" $
      ["f() = $*[ #alpine:3.22.2{network:\"none\"} ] echo hi"]
        `formatsTo` ["f() = $*[#alpine:3.22.2{ network: \"none\" }] echo hi"]

    it "formats the holes of a command, and leaves the text around them" $
      ["f(xs: Array<String>) = $ echo  #{ xs|>join(\" \") }  #!{xs[0]}"]
        `formatsTo` ["f(xs: Array<String>) = $ echo  #{xs |> join(\" \")}  #!{xs[0]}"]

    it "copies a hole whose formatting would break its line" $
      unchanged ["x = $ echo #{try { 1 } finally { null; null }}"]

    it "keeps a command's line to itself" $
      unchanged ["xs = [", "  $ ls", "]"]

    it "lets a braced command share its line, with one space inside its braces" $ do
      unchanged ["xs = [${ ls }, $[#local] { pwd } |> trim]"]
      ["xs = [  ${ls}  ,${  pwd   }]"] `formatsTo` ["xs = [${ ls }, ${ pwd }]"]

    it "pads a braced command that starts or ends with a hole" $
      ["f(c: String) = ${#{c}}", "g(c: String) = ${echo #{${echo #{c}}}}"]
        `formatsTo` ["f(c: String) = ${ #{c} }", "g(c: String) = ${ echo #{${ echo #{c} }} }"]

    it "counts the braces in a braced command and pads only its own" $
      ["f() = ${awk '{print $1}' f}", "g() = ${echo \\}}"]
        `formatsTo` ["f() = ${ awk '{print $1}' f }", "g() = ${ echo \\} }"]

    it "leaves the braces of a braced command that ends in an escaped space" $
      unchanged ["f() = ${echo a\\ }"]

    it "puts a command string written after its head one level deeper" $ do
      ["f() = $[#local]", "        ls -l"] `formatsTo` ["f() = $[#local]", "  ls -l"]
      ["g() = do {", "  x = $2   ", "      echo #{ 1 } \\", "  b", "  x", "}"]
        `formatsTo` ["g() = do {", "  x = $2", "    echo #{1} \\", "  b", "  x", "}"]

    it "copies the lines of a braced command as written" $
      unchanged ["f() = ${", "  ls |", "    sort", "} |> trim"]

  describe "trailing commas and signature lines" $ do
    it "keeps a trailing comma before a closing bracket on its own line, and drops one before a bracket that is not" $ do
      unchanged ["xs = [", "  1,", "  2,", "]"]
      ["xs = [1, 2,]", "f(a: Number,) = g(a,)"] `formatsTo` ["xs = [1, 2]", "f(a: Number) = g(a)"]
      unchanged ["type R = Record<", "  a: Number,", ">"]

    it "keeps a within and an = that begin a line" $ do
      unchanged ["f(): Number", "  within { outbound: false }", "  = 1"]
      ["f(v: Number): Number", "      where it > v", "    =   v + 1"]
        `formatsTo` ["f(v: Number): Number", "  where it > v", "  = v + 1"]
      unchanged ["x: Number", "  within { outbound: false } =", "  1"]

  describe "errors" $ do
    it "reports a syntax error instead of formatting" $
      fmt ["x = "] `shouldSatisfy` isSyntax

  describe "the repository's own modules" $ do
    files <- runIO ((<>) <$> laskFilesUnder "example" <*> pure ["main.lask"])
    it "are found" $ files `shouldNotBe` []
    forM_ files $ \file ->
      it ("formats " <> file <> " to a fixed point") $ do
        src <- TIO.readFile file
        case formatSource file src of
          Left err -> expectationFailure (show err)
          Right once -> formatSource file once `shouldBe` Right once
  where
    isSyntax (Left (FormatSyntax _)) = True
    isSyntax _ = False
