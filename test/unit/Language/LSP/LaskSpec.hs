{-# LANGUAGE OverloadedStrings #-}

module Language.LSP.LaskSpec (spec) where

import Control.Lens ((^.))
import qualified Data.Aeson as A
import Control.Monad (forM_, unless)
import Data.Char (isDigit)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Language.LSP.Lask (Config (..), parseConfigFrom, formattingEdits, lexSemanticTokens, quickFixes, uriPath)
import qualified Language.LSP.Lask as Lsp
import qualified Language.LSP.Protocol.Lens as L
import Language.LSP.Protocol.Types
import Language.Lask (EditorCache, newEditorCache)
import qualified Language.Lask as Lask
import qualified Language.Lask.Diagnostic as D
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | (line, startChar, length, type), all 0-based as in the protocol.
type Atom = (Int, Int, Int, SemanticTokenTypes)

toks :: Text -> [Atom]
toks src = case lexSemanticTokens "test.lask" src of
  Right ts ->
    [ (fromIntegral l, fromIntegral c, fromIntegral len, typ)
    | SemanticTokenAbsolute l c len typ _ <- ts
    ]
  Left e -> error (show e)

hasAtom :: Text -> Atom -> Expectation
hasAtom src atom = toks src `shouldSatisfy` elem atom

-- | Semantic tokens including the layer elaboration contributes.
semTokens :: FilePath -> Text -> IO [Atom]
semTokens path src = do
  r <- semanticTokens path src
  case r of
    Right ts ->
      pure
        [ (fromIntegral l, fromIntegral c, fromIntegral len, typ)
        | SemanticTokenAbsolute l c len typ _ <- ts
        ]
    Left e -> error (show e)

-- | (line, character, label) of every inlay hint in the document.
hintsFor :: FilePath -> Text -> IO [(UInt, UInt, Text)]
hintsFor path src = do
  hs <- inlayHintsIn path src (Range (Position 0 0) (Position 1000 0))
  pure
    [ (l, c, lbl)
    | InlayHint (Position l c) (InL lbl) _ _ _ _ _ _ <- hs
    ]

spec :: Spec
spec = do
  describe "document formatting (spec 11.11)" $ do
    it "replaces the whole document with its formatted text" $
      formattingEdits "main.lask" "a  =  1\nb = \"\233\128512\""
        `shouldBe` [TextEdit (Range (Position 0 0) (Position 1 9)) "a = 1\nb = \"\233\128512\"\n"]
    it "changes nothing in a formatted document, or one that does not parse" $ do
      formattingEdits "main.lask" "a = 1\n" `shouldBe` []
      formattingEdits "main.lask" "a = \n" `shouldBe` []

  describe "document diagnostics (spec 14.2)" $ do
    let severities src = map (\d -> (d ^. L.severity, d ^. L.code)) . fst <$> documentDiagnostics "main.lask" src
    it "shows an advisory of a valid document as a warning" $
      severities "f(): String = do {\n  async \"x\"\n  \"done\"\n}"
        `shouldReturn` [(Just DiagnosticSeverity_Warning, Just (InR "W-ASYNC-UNUSED"))]
    it "shows an error as an error" $
      severities "x: Number = \"s\""
        `shouldReturn` [(Just DiagnosticSeverity_Error, Just (InR "E-TYPE-MISMATCH"))]
    it "shows nothing for a clean document" $
      severities "a = 1" `shouldReturn` []
    -- A position counts UTF-16 code units: a wide character is one, a
    -- character outside the BMP two, and a tab one.
    it "places an error after a wide character, a tab or an emoji in UTF-16 units" $ do
      let rangeOf src = map (^. L.range) . fst <$> documentDiagnostics "main.lask" src
      rangeOf "x = \"字字\" + zz\n" `shouldReturn` [Range (Position 0 11) (Position 0 13)]
      rangeOf "x = \"\t\" + zz\n" `shouldReturn` [Range (Position 0 10) (Position 0 12)]
      rangeOf "x = \"\128512\" + zz\n" `shouldReturn` [Range (Position 0 11) (Position 0 13)]
    it "shows every independent error (spec 14.3)" $
      map (^. L.range . L.start . L.line) . fst
        <$> documentDiagnostics "main.lask" "a(): Number = \"s\"\nb = nope\nc(): String = 1\n"
        `shouldReturn` [0, 1, 2]
    it "shows an error in an imported module at the start of the document" $
      withSystemTempDirectory "lask-lsp" $ \dir -> do
        writeFile (dir </> "lib.lask") "export a(): Number = 1\n\n\nexport b(): Number = \"s\"\n"
        (ds, _) <- documentDiagnostics (dir </> "main.lask") "import { a } from \"./lib.lask\"\nx: String = a()\n"
        map (^. L.range . L.start . L.line) ds `shouldBe` [0, 1]

  describe "quick fixes (spec 14.3)" $ do
    let uri = Uri "file:///main.lask"
        fixes src = do
          ds <- fst <$> documentDiagnostics "main.lask" src
          pure
            [ (a ^. L.title, [(e ^. L.range, e ^. L.newText) | Just m <- [a ^. L.edit >>= (^. L.changes)], es <- Map.elems m, e <- es])
            | a <- quickFixes uri src ds
            ]
    it "replaces a misspelt name with each suggestion" $
      fixes "hello = 1\nhelp = 2\nmain() = helo\n"
        `shouldReturn` [ ("Change to 'hello'", [(Range (Position 2 9) (Position 2 13), "hello")]),
                         ("Change to 'help'", [(Range (Position 2 9) (Position 2 13), "help")])
                       ]
    it "offers none where the range holds more than the name" $
      fixes "hello(--dry_run: Bool = false) = 1\nmain() = hello(dry_rnu = true)\n" `shouldReturn` []

  describe "comments" $ do
    it "emits comment tokens for line comments" $
      -- "// hi" occupies columns 0-4 on line 0.
      hasAtom "// hi\na = 1" (0, 0, 5, SemanticTokenTypes_Comment)
    it "counts a token's start and length in UTF-16 units" $ do
      hasAtom "a = '\128512' + n\n" (0, 4, 4, SemanticTokenTypes_String)
      hasAtom "a = '\128512' + n\n" (0, 9, 1, SemanticTokenTypes_Operator)
      hasAtom "a = '字\t' + n\n" (0, 9, 1, SemanticTokenTypes_Operator)
    it "emits comment tokens for each line of a block comment" $ do
      let src = "/* a\nb */\nx = 1"
      hasAtom src (0, 0, 4, SemanticTokenTypes_Comment)
      hasAtom src (1, 0, 4, SemanticTokenTypes_Comment)
    it "keeps surrounding code tokens intact" $ do
      let src = "a = 1 // trailing"
      hasAtom src (0, 0, 1, SemanticTokenTypes_Variable)
      hasAtom src (0, 6, 11, SemanticTokenTypes_Comment)

  describe "string interpolation" $ do
    -- s = "Hi, #{name}!"
    let src = "s = \"Hi, #{name}!\""
    it "highlights the interpolated expression" $
      hasAtom src (0, 11, 4, SemanticTokenTypes_Variable)
    it "keeps the string segments around the interpolation" $ do
      -- Opening segment: from the quote up to the nested tokens.
      toks src
        `shouldSatisfy` any
          (\(l, c, _, typ) -> l == 0 && c == 4 && typ == SemanticTokenTypes_String)
      -- Closing segment ends at the closing quote.
      toks src
        `shouldSatisfy` any
          (\(_, c, _, typ) -> c > 11 && typ == SemanticTokenTypes_String)
    it "highlights nested expressions recursively" $
      -- x + 1 inside the interpolation
      hasAtom "s = \"v=#{x + 1}\"" (0, 11, 1, SemanticTokenTypes_Operator)

  describe "command expressions" $ do
    it "marks $ as a function token" $
      -- f() = $ echo hi
      hasAtom "f() = $ echo hi" (0, 6, 1, SemanticTokenTypes_Function)
    it "marks stream selectors as part of the function head" $ do
      hasAtom "f() = $* ls" (0, 6, 2, SemanticTokenTypes_Function)
      hasAtom "f() = $2 ls" (0, 6, 2, SemanticTokenTypes_Function)
    it "renders the command text as string segments" $
      toks "f() = $ echo hi"
        `shouldSatisfy` any
          (\(_, c, _, typ) -> c > 6 && typ == SemanticTokenTypes_String)
    it "highlights interpolation inside commands" $
      -- f() = $ echo #{msg}
      hasAtom "f() = $ echo #{msg}" (0, 15, 3, SemanticTokenTypes_Variable)
    it "highlights the environment expression in commands" $
      -- f() = $[#alpine:3.20] ls   (env head starts at col 8, length 12)
      hasAtom "f() = $[#alpine:3.20] ls" (0, 8, 12, SemanticTokenTypes_Macro)
    it "leaves the env brackets out of the command string" $ do
      -- f() = $[#local] ls   (`[` at col 7, `]` at col 14)
      let ts = toks "f() = $[#local] ls"
      ts `shouldSatisfy` notElem (0, 7, 1, SemanticTokenTypes_String)
      ts `shouldSatisfy` all (\(_, c, len, _) -> c > 14 || c + len <= 14)
      hasAtom "f() = $[#local] ls" (0, 15, 3, SemanticTokenTypes_String)
    it "closes the env at its own bracket, not at a list inside it" $ do
      -- f() = $[e(x = [])] ls   (inner `]` at col 15, env `]` at col 17)
      let ts = toks "f() = $[e(x = [])] ls"
      ts `shouldSatisfy` all (\(_, c, len, _) -> c > 17 || c + len <= 17)
      hasAtom "f() = $[e(x = [])] ls" (0, 18, 3, SemanticTokenTypes_String)
    it "leaves the braces of a braced command out of the command string" $ do
      -- f() = $[#local] { ls }   (`{` at col 16, `}` at col 21)
      let ts = toks "f() = $[#local] { ls }"
      ts `shouldSatisfy` all (\(_, c, len, _) -> c + len <= 16 || c > 16)
      ts `shouldSatisfy` all (\(_, c, len, _) -> c + len <= 21)
      hasAtom "f() = $[#local] { ls }" (0, 17, 4, SemanticTokenTypes_String)
    it "leaves the braces of a multi-line braced command out of the command string" $ do
      let ts = toks "f() = ${\n  ls\n}"
      ts `shouldSatisfy` all (\(l, c, len, _) -> not (l == 0 && c <= 7 && 7 < c + len))
      ts `shouldSatisfy` all (\(l, c, _, _) -> not (l == 2 && c == 0))

  describe "command words (spec 10.9)" $ do
    let src = "command { \"go\" } on #golang:1.25\nf() = $ go test ./...\n"

    it "marks a dispatching command word as a reference, not string text" $ do
      ts <- semTokens "test.lask" src
      -- line 1, column 8: the `go` that carries the environment
      ts `shouldSatisfy` elem (1, 8, 2, SemanticTokenTypes_Function)

    it "leaves the rest of the command string as string text" $ do
      ts <- semTokens "test.lask" src
      ts `shouldSatisfy` any (\(l, c, _, typ) -> l == 1 && c >= 10 && typ == SemanticTokenTypes_String)

    it "marks nothing when no word carries the environment" $ do
      ts <- semTokens "test.lask" "f() = $[#local] go test\n"
      let inCommand = [t | t@(l, c, _, typ) <- ts, l == 0, c > 15, typ == SemanticTokenTypes_Function]
      inCommand `shouldBe` []

  describe "settings (spec 11.13)" $ do
    let on = Config {cfgInlayHints = True}
    it "reads inlayHints, and keeps a setting left out" $ do
      parseConfigFrom on (A.object ["inlayHints" A..= False]) `shouldBe` Right (Config False)
      parseConfigFrom (Config False) (A.object []) `shouldBe` Right (Config False)
      parseConfigFrom on A.Null `shouldBe` Right on
    it "rejects a setting of the wrong type" $
      parseConfigFrom on (A.object ["inlayHints" A..= ("no" :: Text)]) `shouldSatisfy` either (const True) (const False)

  describe "inlay hints (spec 10.9)" $ do
    it "shows the environment dispatch derived, in the notation of the source" $ do
      hs <- hintsFor "test.lask" "command { \"go\" } on #golang:1.25\nf() = $ go test ./...\n"
      -- reads as `$[#golang:1.25] go test ./...`
      hs `shouldBe` [(1, 7, "[#golang:1.25]")]

    it "places the bracket after a stream selector" $ do
      hs <- hintsFor "test.lask" "command { \"go\" } on #golang:1.25\nf() = $* go test\n"
      hs `shouldBe` [(1, 8, "[#golang:1.25]")]

    it "shows nothing where the expression carries an environment" $ do
      -- Each of these says where it runs; a second bracket in front of
      -- the first would only be noise.
      byLiteral <- hintsFor "test.lask" "f() = $[#local] ls\n"
      byLiteral `shouldBe` []
      byBinding <- hintsFor "test.lask" "e = #golang:1.25\nf() = $[e] go test\n"
      byBinding `shouldBe` []
      byExpression <-
        hintsFor
          "test.lask"
          "es: Map<String, Environment> = {\"a\": #local}\nf(k: String) = $[es[k]] ls\n"
      byExpression `shouldBe` []

    it "anchors on the $ of a command continued across lines" $ do
      hs <-
        hintsFor
          "test.lask"
          ( "command { \"npm\" } on #node:20\n"
              <> "f(u: String) = $ cd web && npm ci && \\\n"
              <> "  VITE_API_URL=\"#{u}\" \\\n"
              <> "  npm run build\n"
          )
      hs `shouldBe` [(1, 16, "[#node:20]")]

  describe "plain tokens" $ do
    it "still maps keywords, types, numbers" $ do
      let src = "add(x: Number): Number = x + 1"
      hasAtom src (0, 7, 6, SemanticTokenTypes_Type)
      hasAtom src (0, 29, 1, SemanticTokenTypes_Number)

  describe "visibility markers" $ do
    it "marks `internal` on a declaration as a keyword" $
      hasAtom "internal x = 1" (0, 0, 8, SemanticTokenTypes_Keyword)
    it "marks `export` on a declaration as a keyword" $
      hasAtom "export f() = 1" (0, 0, 6, SemanticTokenTypes_Keyword)
    it "marks `export ... from` as a keyword" $
      hasAtom "export { a } from \"./lib.lask\"" (0, 0, 6, SemanticTokenTypes_Keyword)
    it "marks a marker after another declaration" $
      hasAtom "a = 1\ninternal b = 2" (1, 0, 8, SemanticTokenTypes_Keyword)

  -- `on` is a contextual keyword (spec ch. 5): a keyword after the
  -- braces of a command declaration, an identifier anywhere else.
  describe "the contextual keyword `on`" $ do
    it "marks `on` in a command declaration as a keyword" $
      hasAtom "command { \"go\" } on #golang:1.25" (0, 17, 2, SemanticTokenTypes_Keyword)
    it "marks it after several words and in the export form" $ do
      hasAtom "command { \"go\", \"gofmt\" } on e" (0, 26, 2, SemanticTokenTypes_Keyword)
      hasAtom "export command { \"go\" } on e" (0, 24, 2, SemanticTokenTypes_Keyword)
    it "leaves `on` an identifier elsewhere" $ do
      hasAtom "on = 1" (0, 0, 2, SemanticTokenTypes_Variable)
      hasAtom "f(on: Number) = on" (0, 16, 2, SemanticTokenTypes_Variable)
    it "marks `command` in an import as a keyword" $
      hasAtom "import command { \"go\" } from \"./tools.lask\"" (0, 7, 7, SemanticTokenTypes_Keyword)

  -- `within` is a contextual keyword (spec 3.3): a keyword before the
  -- brace of an access constraint, an identifier anywhere else.
  describe "the contextual keyword `within`" $ do
    it "marks a module constraint and a function's as keywords" $ do
      hasAtom "within { volumes: false }" (0, 0, 6, SemanticTokenTypes_Keyword)
      hasAtom "f(): String within { outbound: false } = \"x\"" (0, 12, 6, SemanticTokenTypes_Keyword)
    it "marks `within` before a name, and `access` before the name it declares" $ do
      hasAtom "within Offline" (0, 0, 6, SemanticTokenTypes_Keyword)
      hasAtom "f() within m.Offline = 1" (0, 4, 6, SemanticTokenTypes_Keyword)
      hasAtom "access Offline = { runs: false }" (0, 0, 6, SemanticTokenTypes_Keyword)
      hasAtom "access = 1" (0, 0, 6, SemanticTokenTypes_Variable)
    it "leaves `within` an identifier elsewhere" $ do
      hasAtom "within = 1" (0, 0, 6, SemanticTokenTypes_Variable)
      hasAtom "f(within: Number) = within" (0, 20, 6, SemanticTokenTypes_Variable)

  -- `where` is a contextual keyword (spec 3.3): a keyword directly
  -- after the type of an annotation or a type alias, an identifier
  -- anywhere else.
  describe "the contextual keyword `where`" $ do
    it "marks `where` after the type of an alias and of an annotation" $ do
      hasAtom "type Port = Number where it >= 1" (0, 19, 5, SemanticTokenTypes_Keyword)
      hasAtom "f(p: Number where it > 0): Number = p" (0, 12, 5, SemanticTokenTypes_Keyword)
      hasAtom "f(p: Number): String where length(it) > 0 = \"x\"" (0, 21, 5, SemanticTokenTypes_Keyword)
      hasAtom "type P = m.Port where it > 1" (0, 16, 5, SemanticTokenTypes_Keyword)
    it "marks `where` after a type with arguments" $ do
      hasAtom "type A = Array<Number> where size(it) > 0" (0, 23, 5, SemanticTokenTypes_Keyword)
      hasAtom "type A = Array<Array<Number>> where size(it) > 0" (0, 30, 5, SemanticTokenTypes_Keyword)
    it "leaves `where` an identifier elsewhere" $ do
      hasAtom "where = 1" (0, 0, 5, SemanticTokenTypes_Variable)
      hasAtom "f(where: Number): Bool = 1 > where" (0, 29, 5, SemanticTokenTypes_Variable)
      hasAtom "f(where: Number): Bool = 1 < 2 > where" (0, 33, 5, SemanticTokenTypes_Variable)
    it "marks the !! of an assumed refinement with its `where`" $ do
      hasAtom "type Port = Number where!! it >= 1" (0, 19, 5, SemanticTokenTypes_Keyword)
      hasAtom "type Port = Number where!! it >= 1" (0, 24, 2, SemanticTokenTypes_Keyword)
      hasAtom "f(p: Number where !! it > 0): Number = p" (0, 18, 2, SemanticTokenTypes_Keyword)
      hasAtom "type Port = Number where\n  !! it >= 1" (1, 2, 2, SemanticTokenTypes_Keyword)
    it "marks a `where` that begins the line after a type" $ do
      hasAtom "type Port = Number\n  where it >= 1" (1, 2, 5, SemanticTokenTypes_Keyword)
      hasAtom "type Port = Number\n  where!! it >= 1" (1, 7, 2, SemanticTokenTypes_Keyword)
    it "leaves a value named `where` on the line after a type an identifier" $ do
      hasAtom "type N = Number\nwhere = 1" (1, 0, 5, SemanticTokenTypes_Variable)
      hasAtom "type N = Number\nwhere: Number = 1" (1, 0, 5, SemanticTokenTypes_Variable)
      hasAtom "type N = Number\nwhere!! = 1" (1, 0, 5, SemanticTokenTypes_Variable)

  describe "command schemas (spec ch. 5)" $ do
    let decl =
          "command { \"go\" } on #golang:1.25 schema { \"go\": { root: { closed: true, style: \"single-dash\", description: \"the Go tool\" }, \
          \subcommands: { \"test\": { closed: true, intermixed: true, description: \"test packages\", options: [\
          \{ names: [\"-v\"], description: \"verbose output\" }, \
          \{ names: [\"-covermode\"], value: \"required\", values: [\"set\", \"count\"] }] }, \
          \\"mod\": {} } } }\n"
        at line = do
          let src = decl <> line <> "\n"
          labels "test.lask" src 1 (fromIntegral (T.length line))
        hoverOn line word = do
          let src = decl <> line <> "\n"
              c = T.length (fst (T.breakOn word line))
          h <- hoverAt "test.lask" src (Position 1 (fromIntegral c))
          pure $ case h of
            Just (Hover (InL (MarkupContent _ t)) _) -> Just t
            _ -> Nothing

    it "offers the subcommands after the command word" $
      at "v() = $ go " >>= (`shouldMatchList` ["test", "mod"])

    it "offers the options of the subcommand reached" $
      at "v() = $ go test -" >>= (`shouldMatchList` ["-v", "-covermode"])

    it "offers the values of an option awaiting one" $ do
      at "v() = $ go test -covermode " >>= (`shouldMatchList` ["set", "count"])
      at "v() = $ go test -covermode=" >>= (`shouldMatchList` ["set", "count"])

    it "replaces the word being written" $ do
      let src = decl <> "v() = $ go test -co\n"
      items <- completionAt "test.lask" src (Position 1 19)
      [r | i <- items, i ^. L.label == "-covermode", Just (InL (TextEdit r _)) <- [i ^. L.textEdit]]
        `shouldBe` [Range (Position 1 16) (Position 1 19)]

    it "offers the subcommands when a space is typed after the command word" $ do
      let src = decl <> "v() = $ go \n"
      items <- completionTriggered (Just " ") "test.lask" src (Position 1 11)
      map (^. L.label) items `shouldMatchList` ["test", "mod"]

    it "offers nothing when a space is typed outside a command string" $ do
      let src = decl <> "v() = 1 \n"
      completionTriggered (Just " ") "test.lask" src (Position 1 8) >>= (`shouldBe` [])

    it "leaves an explicit environment to the language's completion" $
      at "v() = $[#golang:1.25] go test -" >>= (`shouldSatisfy` notElem "-v")

    it "describes an option, a subcommand and the command on hover" $ do
      hoverOn "v() = $ go test -v ./..." "-v" >>= (`shouldSatisfy` maybe False (T.isInfixOf "verbose output"))
      hoverOn "v() = $ go test -v ./..." "test" >>= (`shouldSatisfy` maybe False (T.isInfixOf "test packages"))
      hoverOn "v() = $ go test -v ./..." "go" >>= (`shouldSatisfy` maybe False (T.isInfixOf "the Go tool"))

    it "marks `schema` in a command declaration as a keyword" $ do
      hasAtom "command { \"go\" } on #golang:1.25 schema s" (0, 33, 6, SemanticTokenTypes_Keyword)
      hasAtom "command { \"go\" } on #golang:1.25{memory: \"1g\"} schema s" (0, 47, 6, SemanticTokenTypes_Keyword)
      hasAtom "command { \"go\" } on schema" (0, 20, 6, SemanticTokenTypes_Variable)
      hasAtom "schema = 1" (0, 0, 6, SemanticTokenTypes_Variable)

  describe "hover" $ do
    it "reads a position after an emoji in UTF-16 units" $ do
      let emojiSrc = "inc(x: Number): Number = x + 1\ny = [\"\128512\", inc(2)]\n"
      h <- hoverAt "test.lask" emojiSrc (Position 1 11) -- `inc`, after the two units of 😀
      fmap (^. L.range) h `shouldBe` Just (Just (Range (Position 1 11) (Position 1 14)))
    let src =
          "// Adds one.\n\
          \// Second line.\n\
          \inc(x: Number): Number = x + 1\n\
          \y = inc(2)\n"
        hoverText l c = do
          h <- hoverAt "test.lask" src (Position l c)
          pure $ case h of
            Just (Hover (InL (MarkupContent _ t)) _) -> Just t
            _ -> Nothing
    it "shows the type of a referenced function" $ do
      t <- hoverText 3 4 -- `inc` in `y = inc(2)`
      t `shouldSatisfy` maybe False (T.isInfixOf "inc: Function<Number, Number>")
    it "shows the comment block above the declaration" $ do
      t <- hoverText 3 4
      t `shouldSatisfy` maybe False (T.isInfixOf "Adds one.\nSecond line.")
    it "shows type and docs on the declaration name itself" $ do
      t <- hoverText 2 0 -- `inc` at its definition
      t `shouldSatisfy` maybe False (T.isInfixOf "inc: Function<Number, Number>")
      t `shouldSatisfy` maybe False (T.isInfixOf "Adds one.")
    it "shows the type of local parameter references" $ do
      t <- hoverText 2 25 -- trailing `x` in the body
      t `shouldSatisfy` maybe False (T.isInfixOf "x: Number")
    describe "of a refined type (spec 4.7)" $ do
      let refined =
            "type Pos = Number where it > 0\n\
            \limit: Pos = 3\n\
            \f(n: Pos, m: Number where it < n): Number = n + m + limit\n"
          refinedText l c = do
            h <- hoverAt "test.lask" refined (Position l c)
            pure $ case h of
              Just (Hover (InL (MarkupContent _ t)) _) -> Just t
              _ -> Nothing
      it "shows the predicate of a parameter, as written" $ do
        t <- refinedText 2 48 -- `m` in the body
        t `shouldSatisfy` maybe False (T.isInfixOf "m: Number where it < n")
      it "shows the alias of a parameter, and its predicate" $ do
        t <- refinedText 2 44 -- `n` in the body
        t `shouldSatisfy` maybe False (T.isInfixOf "n: Pos (Number where it > 0)")
      it "shows the predicate of a refined value" $ do
        t <- refinedText 2 52 -- `limit` in the body
        t `shouldSatisfy` maybe False (T.isInfixOf "limit: Pos (Number where it > 0)")
      it "shows the predicate on the declaration name" $ do
        t <- refinedText 1 0
        t `shouldSatisfy` maybe False (T.isInfixOf "limit: Pos (Number where it > 0)")
      it "shows an assumed predicate with where!!" $ do
        let assumed = "type Pos = Number where!! it > 0\nlimit: Pos = 3\nf(m: Number where!! it < 9): Number = m + limit\n"
            textAt l c = do
              h <- hoverAt "test.lask" assumed (Position l c)
              pure $ case h of
                Just (Hover (InL (MarkupContent _ t)) _) -> Just t
                _ -> Nothing
        t1 <- textAt 1 0
        t1 `shouldSatisfy` maybe False (T.isInfixOf "limit: Pos (Number where!! it > 0)")
        t2 <- textAt 2 38 -- `m` in the body
        t2 `shouldSatisfy` maybe False (T.isInfixOf "m: Number where!! it < 9")
      it "shows the predicates of an alias of an alias held differently in order" $ do
        let mixed = "type Pos = Number where!! it > 0\ntype Small = Pos where it < 10\nlimit: Small = 3\n"
        h <- hoverAt "test.lask" mixed (Position 2 0)
        let t = case h of
              Just (Hover (InL (MarkupContent _ x)) _) -> Just x
              _ -> Nothing
        t `shouldSatisfy` maybe False (T.isInfixOf "limit: Small (Number where!! it > 0 where it < 10)")
    it "shows the documentation of a builtin" $ do
      h <- hoverAt "test.lask" "f(xs: Array<Number>) = map(xs, \\(x: Number) -> x + 1)\n" (Position 0 24)
      let t = case h of
            Just (Hover (InL (MarkupContent _ x)) _) -> Just x
            _ -> Nothing
      t `shouldSatisfy` maybe False (T.isInfixOf "map<T, U>: Function<Array<T>, Function<T, U>, Array<U>>")
      t `shouldSatisfy` maybe False (T.isInfixOf "`map(xs, f)` applies `f`")
      t `shouldSatisfy` maybe False (T.isInfixOf "spec 15.4")
    it "shows the bound of a builtin's type parameter (spec 4.2)" $ do
      h <- hoverAt "test.lask" "f(xs: Array<Number>) = sort(xs)\n" (Position 0 24)
      let t = case h of
            Just (Hover (InL (MarkupContent _ x)) _) -> Just x
            _ -> Nothing
      t `shouldSatisfy` maybe False (T.isInfixOf "sort<T: orderable>: Function<Array<T>, Array<T>>")
    it "shows the bounds of a declaration's type parameters" $ do
      h <- hoverAt "test.lask" "largest<T: orderable>(xs: Array<T>): T = xs[0]\ny = largest([1])\n" (Position 1 5)
      let t = case h of
            Just (Hover (InL (MarkupContent _ x)) _) -> Just x
            _ -> Nothing
      t `shouldSatisfy` maybe False (T.isInfixOf "largest<T: orderable>")
    it "does not take a local shadowing a builtin for the builtin" $ do
      h <- hoverAt "test.lask" "f(size: Number): Number = size\n" (Position 0 26)
      let t = case h of
            Just (Hover (InL (MarkupContent _ x)) _) -> Just x
            _ -> Nothing
      t `shouldBe` Just "```lask\nsize: Number\n```"
    describe "a word sharing a top-level declaration's name" $ do
      let shadowSrc = "a() = 123\n\nb() = do {\n  c = { a: 1 }\n  c.a\n}\n\nexport d = 1\n"
          shadowHover l c = do
            h <- hoverAt "test.lask" shadowSrc (Position l c)
            pure $ case h of
              Just (Hover (InL (MarkupContent _ x)) _) -> Just x
              _ -> Nothing
      it "shows the field's type on a field access" $
        shadowHover 4 4 >>= (`shouldBe` Just "```lask\na: Number\n```")
      it "is not the declaration on an object literal key" $
        shadowHover 3 8 >>= (`shouldBe` Nothing)
      it "still shows the declaration after `export`" $
        shadowHover 7 7 >>= (`shouldSatisfy` maybe False (T.isInfixOf "d: Number"))
    it "returns nothing on blank positions" $ do
      t <- hoverText 3 1 -- whitespace after `y`
      t `shouldBe` Nothing
    it "shows types of imported symbols with their docs" $
      withSystemTempDirectory "lask-hover" $ \dir -> do
        writeFile (dir </> "lib.lask") "// Doubles a number.\ndouble(n: Number): Number = n * 2\n"
        let docSrc = "import { double } from \"./lib.lask\"\nf() = double(3)\n"
        h <- hoverAt (dir </> "main.lask") docSrc (Position 1 6) -- `double` reference
        let t = case h of
              Just (Hover (InL (MarkupContent _ x)) _) -> Just x
              _ -> Nothing
        t `shouldSatisfy` maybe False (T.isInfixOf "double: Function<Number, Number>")
        t `shouldSatisfy` maybe False (T.isInfixOf "Doubles a number.")

  describe "document paths" $ do
    it "strips the file:// scheme from document URIs" $
      uriPath (Uri "file:///tmp/proj/main.lask") `shouldBe` "/tmp/proj/main.lask"
    it "resolves imports relative to the document's directory" $
      withSystemTempDirectory "lask-lsp" $ \dir -> do
        writeFile (dir </> "a.lask") "a = 1\n"
        let docUri = Uri ("file://" <> T.pack (dir </> "main.lask"))
        ds <- checkText (uriPath docUri) "import { a } from \"./a.lask\"\nx = a"
        ds `shouldBe` []

  describe "completion" $ do
    it "offers the parameters of the enclosing function" $ do
      -- Cursor on `a` in the body of `add`.
      ls <- labels "test.lask" "add(a: Number, b: Number) = a + b" 0 28
      ls `shouldSatisfy` elem "a"
      ls `shouldSatisfy` elem "b"
    it "does not offer parameters of other declarations" $ do
      ls <- labels "test.lask" "f(only: Number) = 1\ng() = 2" 1 6
      ls `shouldSatisfy` notElem "only"
    it "offers do-block bindings made before the cursor" $ do
      let src = "f() = do {\n  x = 1\n  y = 2\n}\n"
      ls <- labels "test.lask" src 2 6
      ls `shouldSatisfy` elem "x"
      ls `shouldSatisfy` notElem "y"
    it "offers builtins with their type as detail" $ do
      items <- completionAt "test.lask" "x = to" (Position 0 6)
      map (^. L.label) items `shouldSatisfy` elem "to_lower"
      [i ^. L.detail | i <- items, i ^. L.label == "to_lower"]
        `shouldBe` [Just "Function<String, String>"]
    it "leaves narrowing to the client" $ do
      -- The client matches case-insensitively and fuzzily, so a
      -- candidate must not be dropped just because the typed word is
      -- not a literal prefix of it.
      ls <- labels "test.lask" "x = cA" 0 6
      ls `shouldSatisfy` elem "concat_array"
    it "offers reserved words" $ do
      ls <- labels "test.lask" "im" 0 2
      ls `shouldSatisfy` elem "import"
    it "offers the visibility markers" $ do
      ls <- labels "test.lask" "e" 0 1
      ls `shouldSatisfy` elem "export"
      ls `shouldSatisfy` elem "internal"
    it "ranks module top-level names above builtins and reserved words" $ do
      items <- completionAt "test.lask" "inc(x: Number) = x + 1\ny = i" (Position 1 5)
      let sortTextOf n = [i ^. L.sortText | i <- items, i ^. L.label == n]
      sortTextOf "inc" `shouldBe` [Just "2-inc"]
      sortTextOf "import" `shouldBe` [Just "6-import"]
    it "offers keyword parameters of the call being written" $ do
      let src = "greet(--name: String = \"World\") = name\ny = greet()"
      items <- completionAt "test.lask" src (Position 1 10)
      [i ^. L.insertText | i <- items, i ^. L.label == "name"]
        `shouldBe` [Just "name = "]
    it "offers the public members of a namespace after a dot" $
      withSystemTempDirectory "lask-completion" $ \dir -> do
        writeFile (dir </> "lib.lask") "double(n: Number): Number = n * 2\nhidden = 1\n"
        let src = "import * as m from \"./lib.lask\"\nf() = m."
        ls <- labels (dir </> "main.lask") src 1 8
        ls `shouldMatchList` ["double", "hidden"]
    -- A re-exported name is declared in another module, and its keyword
    -- parameters come from there (spec 5).
    it "offers keyword parameters of a re-exported function called through a namespace" $
      withSystemTempDirectory "lask-completion" $ \dir -> do
        writeFile (dir </> "impl.lask") "greet(--name: String = \"World\") = name\n"
        writeFile (dir </> "lib.lask") "export { greet } from \"./impl.lask\"\n"
        let src = "import * as m from \"./lib.lask\"\ny = m.greet()"
        ls <- labels (dir </> "main.lask") src 1 12
        ls `shouldSatisfy` elem "name"
    it "still offers builtins and reserved words when the buffer does not parse" $ do
      ls <- labels "test.lask" "y = }\nz = to" 1 6
      ls `shouldSatisfy` elem "to_json"

  describe "completion resilience" $ do
    it "offers top-level names while a new declaration is being named" $ do
      -- The name being typed is the whole line, so nothing parses.
      ls <- labels "test.lask" "inc(x: Number) = x + 1\ni" 1 1
      ls `shouldSatisfy` elem "inc"
    it "offers top-level names when another declaration is broken" $ do
      ls <- labels "test.lask" "inc(x: Number) = x + 1\nbroken(\ny = i" 2 5
      ls `shouldSatisfy` elem "inc"
    it "offers top-level names inside an unclosed block" $ do
      ls <- labels "test.lask" "f() = do {\n  x = 1\ngg = g" 2 6
      ls `shouldSatisfy` elem "gg"
    it "offers names bound by an import when the buffer does not parse" $ do
      let src = "import * as m from \"./x.lask\"\nbroken(\ny = m"
      ls <- labels "test.lask" src 2 5
      ls `shouldSatisfy` elem "m"
    it "offers names bound by an export-from when the buffer does not parse" $ do
      let src = "export { a } from \"./x.lask\"\nbroken(\ny = a"
      ls <- labels "test.lask" src 2 5
      ls `shouldSatisfy` elem "a"
    it "offers names declared with a visibility marker when the buffer does not parse" $ do
      let src = "internal inc(x: Number) = x + 1\nbroken(\ny = i"
      ls <- labels "test.lask" src 2 5
      ls `shouldSatisfy` elem "inc"
    it "never offers the healing placeholder" $ do
      ls <- labels "test.lask" "" 0 0
      ls `shouldSatisfy` notElem "_"

  describe "completion after a dot" $ do
    it "offers the fields of a record" $ do
      items <- completionAt "test.lask" "a = {x: 2, y: \"s\"}\nb = a." (Position 1 6)
      map (^. L.label) items `shouldMatchList` ["x", "y"]
      [i ^. L.detail | i <- items, i ^. L.label == "y"] `shouldBe` [Just "String"]
    it "offers the fields of a command result" $ do
      let src = "f() = do {\n  r = $*[#local] echo hi\n  r.\n}"
      ls <- labels "test.lask" src 2 4
      ls `shouldMatchList` ["code", "stderr", "stdout"]
    it "offers nothing for a receiver it cannot resolve" $ do
      ls <- labels "test.lask" "b = zzz." 0 8
      ls `shouldBe` []
    it "offers nothing for a chained receiver" $ do
      ls <- labels "test.lask" "a = {x: {y: 1}}\nb = a.x." 1 8
      ls `shouldBe` []

  describe "completion by position" $ do
    it "offers types, and no values, in a type annotation" $ do
      ls <- labels "test.lask" "type Pair = Record<a: Number>\nvalue = 1\nf(x: P) = x" 2 6
      ls `shouldSatisfy` elem "Pair"
      ls `shouldSatisfy` elem "String"
      ls `shouldSatisfy` notElem "value"
      ls `shouldSatisfy` notElem "to_lower"
    it "offers types in a return type, a type argument and a union" $ do
      ls1 <- labels "test.lask" "f(): S = \"\"" 0 6
      ls1 `shouldSatisfy` elem "String"
      ls2 <- labels "test.lask" "f(xs: Array<N>) = xs" 0 13
      ls2 `shouldSatisfy` elem "Number"
      ls3 <- labels "test.lask" "x: String | N = null" 0 13
      ls3 `shouldSatisfy` elem "Null"
      ls4 <- labels "test.lask" "type T = Record<a: N>" 0 20
      ls4 `shouldSatisfy` elem "Number"
    it "offers the type parameters of the declaration being written" $ do
      ls <- labels "test.lask" "first<T>(xs: Array<T>): X = xs[0]" 0 25
      ls `shouldSatisfy` elem "T"
    it "offers values after the colon of a record literal" $ do
      ls <- labels "test.lask" "value = 1\nr = { a: v }" 1 10
      ls `shouldSatisfy` elem "value"
      ls `shouldSatisfy` notElem "String"
    it "offers values after the colon of a for loop" $ do
      ls <- labels "test.lask" "xs = [1]\nf() = for (x: x) { x }" 1 15
      ls `shouldSatisfy` elem "xs"
    it "offers a namespace's types, and no values, after a dot in a type" $
      withSystemTempDirectory "lask-completion" $ \dir -> do
        writeFile (dir </> "lib.lask") "type Point = Record<x: Number>\nf(n: Number): Number = n\n"
        let src = "import * as m from \"./lib.lask\"\ng(p: m.P) = p"
        ls <- labels (dir </> "main.lask") src 1 8
        ls `shouldBe` ["Point"]
    it "offers types and else at the head of an arm of a case on a value" $ do
      let src = "value = 1\nf(a) = case (a) {\n  S\n}"
      ls <- labels "test.lask" src 2 3
      ls `shouldSatisfy` elem "String"
      ls `shouldSatisfy` elem "else"
      ls `shouldSatisfy` notElem "value"
    it "offers values in the guards of a case without a value" $ do
      let src = "value = 1\nf() = case {\n  v\n}"
      ls <- labels "test.lask" src 2 3
      ls `shouldSatisfy` elem "value"
    it "offers the access constraints after within" $ do
      let src = "access Sealed = { secrets: false }\ntype Pair = Record<a: Number>\nf() within S = 1"
      ls <- labels "test.lask" src 2 12
      ls `shouldBe` ["Sealed"]
    it "offers the namespaces that hold access constraints after within" $
      withSystemTempDirectory "lask-completion" $ \dir -> do
        writeFile (dir </> "acc.lask") "access Sealed = { secrets: false }\nlimit = 1\n"
        writeFile (dir </> "lib.lask") "type Point = Record<x: Number>\n"
        let src = "import * as acc from \"./acc.lask\"\nimport * as lib from \"./lib.lask\"\nf() within a = 1"
        ls <- labels (dir </> "main.lask") src 2 12
        ls `shouldSatisfy` elem "acc"
        ls `shouldSatisfy` notElem "lib"
    it "offers a namespace's access constraints, and nothing else, after a dot in within" $
      withSystemTempDirectory "lask-completion" $ \dir -> do
        writeFile (dir </> "acc.lask") "access Sealed = { secrets: false }\naccess Offline = { outbound: false }\ntype Point = Record<x: Number>\nlimit = 1\n"
        let imp = "import * as acc from \"./acc.lask\"\n"
        ls1 <- labels (dir </> "main.lask") (imp <> "f() within acc. = 1") 1 15
        sort ls1 `shouldBe` ["Offline", "Sealed"]
        ls2 <- labels (dir </> "main.lask") (imp <> "f() within acc.Sealed & acc.O = 1") 1 29
        sort ls2 `shouldBe` ["Offline", "Sealed"]
        ls3 <- labels (dir </> "main.lask") (imp <> "within acc.\nf() = 1") 1 11
        sort ls3 `shouldBe` ["Offline", "Sealed"]
    it "offers no access constraint as a type" $ do
      let src = "access Sealed = { secrets: false }\nf(x: S) = x"
      ls <- labels "test.lask" src 1 6
      ls `shouldSatisfy` notElem "Sealed"
    it "offers the fields of an access constraint not yet written" $ do
      ls <- labels "test.lask" "access A = { secrets: false, o }" 0 30
      ls `shouldSatisfy` elem "outbound"
      ls `shouldSatisfy` elem "runs"
      ls `shouldSatisfy` notElem "secrets"
      ls `shouldSatisfy` notElem "to_lower"
      ls2 <- labels "test.lask" "f() within { r } = 1" 0 14
      ls2 `shouldSatisfy` elem "runs"
    it "offers the run options of an environment, written as fields" $ do
      items <- completionAt "test.lask" "e = #alpine:3.22{ network: \"none\", w }" (Position 0 36)
      let ls = map (^. L.label) items
      ls `shouldSatisfy` elem "workdir"
      ls `shouldSatisfy` notElem "network"
      [i ^. L.insertText | i <- items, i ^. L.label == "workdir"] `shouldBe` [Just "workdir: "]
    it "offers the image options of an environment head, written as arguments" $ do
      items <- completionAt "test.lask" "e = #alpine:3.22(p)" (Position 0 18)
      [i ^. L.insertText | i <- items, i ^. L.label == "platform"] `shouldBe` [Just "platform = "]
    it "offers the run options as the keyword parameters of runnable" $ do
      ls <- labels "test.lask" "r = runnable(#alpine:3.22, w)" 0 28
      ls `shouldSatisfy` elem "workdir"
    it "leaves out a keyword parameter the call already binds" $ do
      let src = "greet(--name: String = \"a\", --loud: Bool = false) = name\ny = greet(name = \"b\", )"
      ls <- labels "test.lask" src 1 22
      ls `shouldSatisfy` elem "loud"
      ls `shouldSatisfy` notElem "name"
    it "offers the contextual keywords" $ do
      ls <- labels "test.lask" "f() w" 0 5
      ls `shouldSatisfy` elem "within"
      ls `shouldSatisfy` elem "where"

  describe "go to definition" $ do
    let lib = "access Sealed = { secrets: false }\ntype Point = Record<x: Number>\ndouble(n: Number): Number = n * 2\n"
        outer = "export * as lib from \"./lib.lask\"\n"
        mainSrc =
          T.unlines
            [ "import * as m from \"./lib.lask\"",
              "import * as o from \"./outer.lask\"",
              "f(p: m.Point): Number within m.Sealed = m.double(1)",
              "g(): Number = o.lib.double(2)",
              "h(double: Number): Number = double",
              "k(): Number = f({ x: 1 }) + g()"
            ]
        withProject act = withSystemTempDirectory "lask-definition" $ \dir -> do
          writeFile (dir </> "lib.lask") lib
          writeFile (dir </> "outer.lask") outer
          act dir
        at dir l c = do
          locs <- definitionsAt (dir </> "main.lask") mainSrc (Position l c)
          pure [(uriToFilePath (loc ^. L.uri), loc ^. L.range . L.start) | loc <- locs]
        inLib dir l c = [(Just (dir </> "lib.lask"), Position l c)]
    it "goes to a declaration through a namespace, in another module" $
      withProject $ \dir -> do
        at dir 2 8 `shouldReturn` inLib dir 1 5
        at dir 2 32 `shouldReturn` inLib dir 0 7
        at dir 2 44 `shouldReturn` inLib dir 2 0
    it "follows a namespace re-exported by another module" $
      withProject $ \dir -> do
        at dir 3 22 `shouldReturn` inLib dir 2 0
        at dir 3 16 `shouldReturn` inLib dir 0 0
    it "goes to the module a namespace or an import path names" $
      withProject $ \dir -> do
        at dir 2 5 `shouldReturn` inLib dir 0 0
        at dir 0 22 `shouldReturn` inLib dir 0 0
        at dir 1 20 `shouldReturn` [(Just (dir </> "outer.lask"), Position 0 0)]
    it "goes to a declaration of this module" $
      withProject $ \dir -> do
        at dir 5 14 `shouldReturn` [(Just (dir </> "main.lask"), Position 2 0)]
        -- The cursor just past the name.
        at dir 5 29 `shouldReturn` [(Just (dir </> "main.lask"), Position 3 0)]
    it "goes to a name written in the environment of a command" $
      withSystemTempDirectory "lask-definition" $ \dir -> do
        writeFile (dir </> "lib.lask") lib
        let src = "import * as m from \"./lib.lask\"\nenv = #alpine:3.22\nx() = $[env] echo #{m.double(1)}\n"
        locs <- definitionsAt (dir </> "main.lask") src (Position 2 9)
        [loc ^. L.range . L.start | loc <- locs] `shouldBe` [Position 1 0]
        locs2 <- definitionsAt (dir </> "main.lask") src (Position 2 25)
        [(uriToFilePath (loc ^. L.uri), loc ^. L.range . L.start) | loc <- locs2] `shouldBe` [(Just (dir </> "lib.lask"), Position 2 0)]
    it "goes to the command declaration of a command word, through the modules that import it" $
      withSystemTempDirectory "lask-definition" $ \dir -> do
        writeFile (dir </> "tools.lask") "command { \"jq\" } on #alpine:3.22\n"
        writeFile (dir </> "outer.lask") "export command { \"jq\" } from \"./tools.lask\"\n"
        let src = "import command { \"jq\" } from \"./outer.lask\"\nx() = ${ jq . }\n"
            target = [(Just (dir </> "tools.lask"), Range (Position 0 10) (Position 0 14))]
            definedAt l c = do
              locs <- definitionsAt (dir </> "main.lask") src (Position l c)
              pure [(uriToFilePath (loc ^. L.uri), loc ^. L.range) | loc <- locs]
        definedAt 1 10 `shouldReturn` target
        definedAt 0 18 `shouldReturn` target
    it "goes to the local binding a name stands for, not to a declaration it shadows" $
      withProject $ \dir ->
        at dir 4 30 `shouldReturn` [(Just (dir </> "main.lask"), Position 4 2)]
    it "goes to the parameters of an instance method and the bindings of a do block" $ do
      let src =
            T.unlines
              [ "class named<T> {",
                "  name(x: T): String",
                "}",
                "instance named<Number> {",
                "  name(n) = to_string(n)",
                "}",
                "f(): Number = do {",
                "  n = 1",
                "  n + 1",
                "}"
              ]
          definedAt l c = map (^. L.range . L.start) <$> definitionsAt "test.lask" src (Position l c)
      definedAt 4 22 `shouldReturn` [Position 4 7]
      definedAt 8 2 `shouldReturn` [Position 7 2]
      -- An instance method is the class's method.
      definedAt 4 2 `shouldReturn` [Position 1 2]
    it "answers nothing, without failing, in a document that does not load" $ do
      locs <- definitionsAt "test.lask" "f( = " (Position 0 0)
      locs `shouldBe` []

  describe "find references" $ do
    let lib = "export double(n: Number): Number = n * 2\nexport type Point = Record<x: Number>\n"
        mainSrc =
          T.unlines
            [ "import * as m from \"./lib.lask\"",
              "import { double as twice } from \"./lib.lask\"",
              "f(p: m.Point): Number = m.double(p.x) + twice(1)",
              "g(double: Number): Number = double",
              "h(): Record<double: Number> = { double: 1 }"
            ]
        withProject act = withSystemTempDirectory "lask-references" $ \dir -> do
          writeFile (dir </> "lib.lask") lib
          act dir
        refs dir l c withDecl = do
          locs <- referencesFor (dir </> "main.lask") mainSrc (Position l c) withDecl
          pure (sort [(takeFileName' (loc ^. L.uri), loc ^. L.range . L.start) | loc <- locs])
        takeFileName' u = maybe "" (reverse . takeWhile (/= '/') . reverse) (uriToFilePath u)
    it "finds every reference in every module, under a name an import gives it too" $
      withProject $ \dir -> do
        r <- refs dir 2 26 True
        r
          `shouldBe` sort
            [ ("lib.lask", Position 0 7),
              ("main.lask", Position 1 9),
              -- The name the import binds it to.
              ("main.lask", Position 1 19),
              ("main.lask", Position 2 26),
              ("main.lask", Position 2 40)
            ]
    it "leaves the declaration out when asked to" $
      withProject $ \dir -> do
        r <- refs dir 2 26 False
        r `shouldSatisfy` notElem ("lib.lask", Position 0 7)
        length r `shouldBe` 4
    it "finds the references of a type through a namespace" $
      withProject $ \dir -> do
        r <- refs dir 2 7 True
        r `shouldBe` sort [("lib.lask", Position 1 12), ("main.lask", Position 2 7)]
    it "finds a local binding in its scope only, and no key or field of the same name" $
      withProject $ \dir -> do
        r <- refs dir 3 28 True
        r `shouldBe` [("main.lask", Position 3 2), ("main.lask", Position 3 28)]

  describe "rename" $ do
    let lib = "export double(n: Number): Number = n * 2\nhalf(n: Number): Number = n / 2\n"
        mainSrc =
          T.unlines
            [ "import { double } from \"./lib.lask\"",
              "f(): Number = double(1)",
              "g(x: Number): Number = do {",
              "  y = x + 1",
              "  double(y)",
              "}",
              "h(--name: String): String = name"
            ]
        withProject act = withSystemTempDirectory "lask-rename" $ \dir -> do
          writeFile (dir </> "lib.lask") lib
          act dir
        rename dir l c new = do
          r <- renameEdits (dir </> "main.lask") mainSrc (Position l c) new
          pure $ case r of
            Left e -> Left e
            Right edit ->
              Right
                ( sort
                    [ (maybe "" (reverse . takeWhile (/= '/') . reverse) (uriToFilePath u), e ^. L.range . L.start)
                    | (u, es) <- maybe [] Map.toList (edit ^. L.changes),
                      e <- es
                    ]
                )
    it "renames a declaration in every module of the project that writes it" $
      withProject $ \dir -> do
        r <- rename dir 1 14 "twice"
        r
          `shouldBe` Right
            ( sort
                [ ("lib.lask", Position 0 7),
                  ("main.lask", Position 0 9),
                  ("main.lask", Position 1 14),
                  ("main.lask", Position 4 2)
                ]
            )
    it "renames a local binding within its scope" $
      withProject $ \dir -> do
        r <- rename dir 3 6 "z"
        r `shouldBe` Right [("main.lask", Position 2 2), ("main.lask", Position 3 6)]
    it "refuses a name the module already has (E-NAME-DUPLICATE)" $
      withProject $ \dir -> do
        r <- rename dir 1 14 "f"
        either (T.isInfixOf "E-NAME-DUPLICATE") (const False) r `shouldBe` True
        r2 <- withSystemTempDirectory "unused" $ \_ -> rename dir 1 14 "half"
        -- `half` is not imported into main, but lib declares it.
        either (T.isInfixOf "E-NAME-DUPLICATE") (const False) r2 `shouldBe` True
    it "refuses a name a local binding would take" $
      withProject $ \dir -> do
        r <- rename dir 1 14 "y"
        r `shouldSatisfy` either (const True) (const False)
        r2 <- rename dir 3 2 "double"
        r2 `shouldSatisfy` either (const True) (const False)
    it "refuses a keyword, a name of the other case and a keyword parameter" $
      withProject $ \dir -> do
        mapM_
          (\new -> rename dir 1 14 new >>= (`shouldSatisfy` either (const True) (const False)))
          ["if", "Double", "true", "stdin", "two words"]
        rename dir 6 3 "label" >>= (`shouldSatisfy` either (const True) (const False))
    it "refuses a declaration of a dependency, which is read-only" $
      withSystemTempDirectory "lask-rename" $ \dir -> do
        let deps = dir </> ".lask" </> "deps" </> "sha256-x"
        createDirectoryIfMissing True deps
        writeFile (deps </> "lib.lask") lib
        let src = "import { double } from \"./.lask/deps/sha256-x/lib.lask\"\nf(): Number = double(1)\n"
        r <- prepareRenameFor (dir </> "main.lask") src (Position 1 14)
        r `shouldSatisfy` either (T.isInfixOf "dependency") (const False)
    it "prepares a rename with the name under the cursor" $
      withProject $ \dir -> do
        r <- prepareRenameFor (dir </> "main.lask") mainSrc (Position 1 16)
        fmap snd r `shouldBe` Right "double"
        fmap ((^. L.start) . fst) r `shouldBe` Right (Position 1 14)

  describe "document symbols" $
    it "outlines the top-level declarations, with the members of a class and an instance" $ do
      let src =
            T.unlines
              [ "type Point = Record<x: Number>",
                "access Sealed = { secrets: false }",
                "class named<T> {",
                "  name(x: T): String",
                "}",
                "instance named<Number> {",
                "  name(n) = to_string(n)",
                "}",
                "export f(): Number = 1",
                "v = 2"
              ]
      syms <- documentSymbols "test.lask" src
      [(s ^. L.name, s ^. L.kind) | s <- syms]
        `shouldBe` [ ("Point", SymbolKind_Interface),
                     ("Sealed", SymbolKind_Constant),
                     ("named", SymbolKind_Class),
                     ("named<Number>", SymbolKind_Object),
                     ("f", SymbolKind_Function),
                     ("v", SymbolKind_Variable)
                   ]
      [map (^. L.name) cs | s <- syms, Just cs <- [s ^. L.children]] `shouldBe` [["name"], ["name"]]
      [s ^. L.selectionRange . L.start | s <- syms, s ^. L.name == "f"] `shouldBe` [Position 8 7]
      [s ^. L.detail | s <- syms, s ^. L.name == "f"] `shouldBe` [Just "Function<Number>"]

  describe "signature help" $ do
    let src = "greet(who: String, --loud: Bool = false): String = who\n"
        sigAt typed = do
          let s = src <> typed
              ls = T.splitOn "\n" s
          h <- signatureHelpAt "test.lask" s (Position (fromIntegral (length ls - 1)) (fromIntegral (T.length (lastLine ls))))
          pure [(si ^. L.label, h' ^. L.activeParameter) | h' <- maybe [] pure h, si <- h' ^. L.signatures]
    it "shows the parameters of the callee in a call being written" $
      sigAt "x = greet(" `shouldReturn` [("greet(who: String, --loud: Bool = false): String", Just (InL 0))]
    it "marks the keyword parameter a keyword argument binds" $
      sigAt "x = greet(\"a\", loud = " `shouldReturn` [("greet(who: String, --loud: Bool = false): String", Just (InL 1))]
    it "marks the first keyword parameter not yet bound past the positional ones" $
      sigAt "x = greet(\"a\", " `shouldReturn` [("greet(who: String, --loud: Bool = false): String", Just (InL 1))]
    it "shows a builtin's argument types" $ do
      r <- sigAt "x = to_upper("
      map fst r `shouldBe` ["to_upper(String): String"]
    it "shows nothing outside a call" $ do
      sigAt "x = [1, " `shouldReturn` []
      sigAt "x = 1" `shouldReturn` []

  describe "navigation invariants" $
    forM_ corpora $ \(name, src, _) ->
      it ("hold at every position and truncation of " <> name) $ do
        forM_ (positions src) $ \(l, c) -> do
          d <- definitionsAt "test.lask" src (Position l c)
          r <- referencesFor "test.lask" src (Position l c) True
          h <- signatureHelpAt "test.lask" src (Position l c)
          -- Showing the answers forces them, so a crash surfaces at
          -- the position that caused it.
          assert (name <> " at " <> show (l, c)) (not (null (show d <> show r <> show h)))
        forM_ [0, 7 .. T.length src] $ \k -> do
          let typed = T.take k src
              typedLines = T.splitOn "\n" typed
              l = fromIntegral (length typedLines - 1)
              c = fromIntegral (T.length (lastLine typedLines))
          syms <- documentSymbols "test.lask" typed
          h <- signatureHelpAt "test.lask" typed (Position l c)
          d <- definitionsAt "test.lask" typed (Position l c)
          assert (name <> " truncated to " <> show k) (not (null (show syms <> show h <> show d)))

  describe "completion edge cases" $ do
    it "offers builtins in an empty document" $ do
      ls <- labels "test.lask" "" 0 0
      ls `shouldSatisfy` elem "to_lower"
    it "handles a column past the end of the line" $ do
      ls <- labels "test.lask" "y = 1\nz = " 1 99
      ls `shouldSatisfy` elem "to_lower"
    it "handles CRLF line endings" $ do
      ls <- labels "test.lask" "inc(x: Number) = x + 1\r\ny = i" 1 5
      ls `shouldSatisfy` elem "inc"
    it "offers locals inside a command interpolation" $ do
      ls <- labels "test.lask" "greet(name: String) = $[#local] echo #{na}" 0 41
      ls `shouldSatisfy` elem "name"

  describe "completion invariants" $
    forM_ corpora $ \(name, src, _) ->
      it ("hold at every position of " <> name) $
        forM_ (positions src) $ \(l, c) -> do
          items <- completionAt "test.lask" src (Position l c)
          let ls = map (^. L.label) items
              caseLabel = name <> " at " <> show (l, c) <> ": "
          -- Comparing the whole list forces the result, so a crash in
          -- the analysis surfaces at the position that caused it.
          assert (caseLabel <> "duplicate labels in " <> show ls) (nub ls == ls)
          forM_ items $ \i ->
            assert
              (caseLabel <> "bad sortText " <> show (i ^. L.sortText) <> " on " <> show (i ^. L.label))
              (sortTextOk i)

  describe "completion while typing" $
    forM_ corpora $ \(name, src, names) -> do
      it ("offers every top-level name of " <> name <> " from a fresh line") $
        forM_ names $ \n ->
          forM_ [1 .. T.length n] $ \k -> do
            let typed = T.take k n
                src' = src <> "\nscratch = " <> typed
                l = fromIntegral (length (T.splitOn "\n" src') - 1)
                c = fromIntegral (10 + k)
            ls <- labels "test.lask" src' l c
            assert
              (name <> ": " <> show n <> " missing after typing " <> show typed)
              (n `elem` ls)
      it ("answers independently of the typed prefix in " <> name) $ do
        -- The client reuses one answer for the rest of the word, so
        -- the answer must not change as the word grows.
        let scratch typed = src <> "\nscratch = " <> typed
            posOf typed =
              ( fromIntegral (length (T.splitOn "\n" (scratch typed)) - 1),
                fromIntegral (10 + T.length typed)
              )
        base <- uncurry (labels "test.lask" (scratch "")) (posOf "")
        forM_ names $ \n ->
          forM_ [1 .. T.length n] $ \k -> do
            let typed = T.take k n
            ls <- uncurry (labels "test.lask" (scratch typed)) (posOf typed)
            assert
              (name <> ": candidates changed after typing " <> show typed)
              (sort ls == sort base)
      it ("survives every truncation of " <> name) $
        forM_ [0, 3 .. T.length src] $ \k -> do
          let typed = T.take k src
              typedLines = T.splitOn "\n" typed
              l = fromIntegral (length typedLines - 1)
              c = fromIntegral (T.length (lastLine typedLines))
          ls <- labels "test.lask" typed l c
          assert
            (name <> " truncated to " <> show k <> ": duplicate labels in " <> show ls)
            (nub ls == ls)

  describe "completion on the repository's own sources" $
    forM_ realSources $ \(file, name) ->
      it ("offers " <> show name <> " while typing in " <> file) $ do
        src <- TIO.readFile file
        forM_ [1 .. T.length name] $ \k -> do
          let typed = T.take k name
              src' = src <> "\nscratch = " <> typed
              l = fromIntegral (length (T.splitOn "\n" src') - 1)
              c = fromIntegral (10 + k)
          ls <- labels file src' l c
          assert
            (file <> ": " <> show name <> " missing after typing " <> show typed)
            (name `elem` ls)

-- | Real sources from the repository, each with a name it declares.
-- The dependencies example does not resolve its import unless the
-- dependency has been fetched, which is exactly the degraded state to
-- cover.
realSources :: [(FilePath, Text)]
realSources =
  [ ("tasks/test.lask", "doctest"),
    ("example/01-projects/01-hello-world/main.lask", "cowsay_hello"),
    ("example/02-language/09-dependencies/main.lask", "status")
  ]

-- | Sources exercising the states a buffer passes through while it is
-- being edited. Each carries the top-level names it defines.
corpora :: [(String, Text, [Text])]
corpora =
  [ ( "a valid module",
      "inc(x: Number): Number = x + 1\ntotal = inc(1)\n",
      ["inc", "total"]
    ),
    ( "a do block",
      "run() = do {\n  a = 1\n  b = a + 1\n  b\n}\n",
      ["run"]
    ),
    ( "a module with a syntax error",
      "inc(x: Number) = x + 1\nbroken(\ntotal = 2\n",
      ["inc", "total"]
    ),
    ( "an unclosed block",
      "inc(x: Number) = x + 1\nrun() = do {\n  a = 1\n",
      ["inc", "run"]
    ),
    ( "CRLF line endings",
      "inc(x: Number) = x + 1\r\ntotal = inc(1)\r\n",
      ["inc", "total"]
    ),
    ( "Japanese comments and strings",
      "// 日本語のコメント\ngreet() = \"こんにちは\"\n",
      ["greet"]
    ),
    ( "an unresolved import",
      "import * as m from \"./missing.lask\"\ninc(x: Number) = x + 1\n",
      ["inc"]
    )
  ]

-- | Every cursor position in a source, including one past each line.
positions :: Text -> [(UInt, UInt)]
positions src =
  [ (fromIntegral l, fromIntegral c)
  | (l, line) <- zip [0 :: Int ..] (T.splitOn "\n" src),
    c <- [0 .. T.length line]
  ]

-- | Sort text is always @\<rank\>-\<label\>@, which is what makes the
-- client show the candidates in resolution order.
sortTextOk :: CompletionItem -> Bool
sortTextOk i = case i ^. L.sortText of
  Nothing -> False
  Just s ->
    let (rank, rest) = T.breakOn "-" s
     in not (T.null rank) && T.all isDigit rank && rest == "-" <> (i ^. L.label)

lastLine :: [Text] -> Text
lastLine ts = case reverse ts of
  (x : _) -> x
  [] -> ""

-- | An assertion that names the failing case, so a sweep reports the
-- position that broke rather than just which check it was.
assert :: String -> Bool -> Expectation
assert caseLabel ok = unless ok (expectationFailure caseLabel)

labels :: FilePath -> Text -> UInt -> UInt -> IO [Text]
labels path src l c = map (^. L.label) <$> completionAt path src (Position l c)

-- The editor features, each asked with nothing compiled before, as the
-- first request for a document is.
fresh :: (EditorCache -> IO a) -> IO a
fresh f = newEditorCache >>= f

checkText :: FilePath -> Text -> IO [D.Diagnostic]
checkText p src = fresh (\c -> Lask.checkText c p src)

hoverAt :: FilePath -> Text -> Position -> IO (Maybe Hover)
hoverAt p src pos = fresh (\c -> Lsp.hoverAt c p src pos)

inlayHintsIn :: FilePath -> Text -> Range -> IO [InlayHint]
inlayHintsIn p src r = fresh (\c -> Lsp.inlayHintsIn c p src r)

semanticTokens :: FilePath -> Text -> IO (Either Text [SemanticTokenAbsolute])
semanticTokens p src = fresh (\c -> Lsp.semanticTokens c p src)

completionAt :: FilePath -> Text -> Position -> IO [CompletionItem]
completionAt p src pos = fresh (\c -> Lsp.completionAt c p src pos)

completionTriggered :: Maybe Text -> FilePath -> Text -> Position -> IO [CompletionItem]
completionTriggered t p src pos = fresh (\c -> Lsp.completionTriggered c t p src pos)

definitionsAt :: FilePath -> Text -> Position -> IO [Location]
definitionsAt p src pos = fresh (\c -> Lsp.definitionsAt c p src pos)

referencesFor :: FilePath -> Text -> Position -> Bool -> IO [Location]
referencesFor p src pos d = fresh (\c -> Lsp.referencesFor c p src pos d)

prepareRenameFor :: FilePath -> Text -> Position -> IO (Either Text (Range, Text))
prepareRenameFor p src pos = fresh (\c -> Lsp.prepareRenameFor c p src pos)

renameEdits :: FilePath -> Text -> Position -> Text -> IO (Either Text WorkspaceEdit)
renameEdits p src pos new = fresh (\c -> Lsp.renameEdits c p src pos new)

documentSymbols :: FilePath -> Text -> IO [DocumentSymbol]
documentSymbols p src = fresh (\c -> Lsp.documentSymbols c p src)

signatureHelpAt :: FilePath -> Text -> Position -> IO (Maybe SignatureHelp)
signatureHelpAt p src pos = fresh (\c -> Lsp.signatureHelpAt c p src pos)

documentDiagnostics :: FilePath -> Text -> IO ([Diagnostic], [Diagnostic])
documentDiagnostics p src = fresh (\c -> Lsp.documentDiagnostics c p src)
