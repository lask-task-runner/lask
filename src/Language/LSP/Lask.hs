{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}

-- | Language server: diagnostics from the full front-end pipeline and
-- semantic tokens straight from the lexer token stream (including
-- comments, interpolation contents and command heads).
module Language.LSP.Lask
  ( serve,
    Config (..),
    parseConfigFrom,
    lexSemanticTokens,
    uriPath,
    hoverAt,
    inlayHintsIn,
    semanticTokens,
    hoverMarkdown,
    completionAt,
    completionTriggered,
    definitionsAt,
    referencesFor,
    prepareRenameFor,
    renameEdits,
    documentSymbols,
    signatureHelpAt,
    documentDiagnostics,
    quickFixes,
    formattingEdits,
  )
where

import Colog.Core (LogAction (..), Severity (..), WithSeverity (..), (<&))
import qualified Colog.Core as L
import Control.Concurrent
import Control.Concurrent.STM
import Control.Lens hiding (Iso)
import Control.Monad (forever, join)
import Control.Monad.IO.Class
import qualified Data.Aeson as J
import qualified Data.Aeson.Types as J (parseEither)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Language.LSP.Diagnostics
import Language.LSP.Logging (defaultClientLogger)
import qualified Language.LSP.Protocol.Lens as LSP
import Language.LSP.Protocol.Message ()
import qualified Language.LSP.Protocol.Message as LSP
import Language.LSP.Protocol.Types
import qualified Language.LSP.Protocol.Types as LSP
import Language.LSP.Server
import Language.LSP.VFS (virtualFileText, virtualFileVersion)
import Control.Exception (IOException)
import qualified Control.Exception as E
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (inits, minimumBy, partition, sortOn, tails)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Text.IO as TIO
import Language.Lask (Compiled (..), EditorCache, Partial (..), compileText, compileTextPartial, forgetDocument, newEditorCache)
import Language.Lask.Builtins.Doc (builtinDocs, renderBuiltinDoc)
import Language.Lask.Builtins.Sig (Scheme (..), builtinSchemes, schemeType)
import qualified Language.Lask.Diagnostic as D
import Language.Lask.Doc (docBlockAbove)
import Language.Lask.CommandSchema (Offer (..), OfferKind (..), Schema (..), Spec (..), Walk (..), describeRole, offersAfter, valuesOf, walkCommand)
import Language.Lask.Core.AST (renderRefinedType)
import Language.Lask.Elaborate (CommandUse (..), CoreDecl (..), CoreProgram (..), HoverInfo (..), SchemaUse (..), declContract, dockerRunOptions, imageOptionNames, readFieldType)
import Language.Lask.Syntax.Shell (ShellReading (..), ShellWord (..), SimpleCommand (..), readShell)
import Language.Lask.ErrorCode (advisoryText, codeText)
import Language.Lask.Lexer (lexTokens, lexTokensWithComments)
import qualified Language.Lask.Lexer.Token as Tok
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import Language.Lask.Module.Resolve (GlobalScope (..), Publics (..), TypeTarget (..), ValueTarget (..), modulePublics, namespaceMember)
import qualified Language.Lask.Syntax.AST as AST
import Language.Lask.Syntax.Printer (formatSource)
import Language.Lask.Syntax.Scope (enclosingCallArgs, localsAt)
import Language.LSP.Lask.Context (Fields (..), Where (..), whereAt)
import Language.LSP.Lask.Navigation (Target (..), definitionAt, prepareRenameAt, referencesAt, renameAt)
import Language.LSP.Lask.Signature (Signature (..), signatureAt)
import Language.LSP.Lask.Symbols (Kind (..), Outline (..), outlineOf)
import Language.Lask.Core.Access (accessFieldNames)
import Language.Lask.Types (Type (..), renderBound, renderType)
import System.Exit (ExitCode (ExitFailure), exitSuccess, exitWith)
import System.FilePath (normalise, takeDirectory, takeFileName, (</>))
import Language.Lask.Deps.File (defaultDepsFileName)
import Language.Lask.Confirm (describeRule, ruleFor)
import qualified Language.Lask.Span as S
import Language.Lask.Utils (Pretty (pretty))

-- | The settings an editor gives the server, under @lask@ (spec
-- 11.13).
newtype Config = Config
  { -- | Whether to show the environment dispatch derives for a command
    -- expression as an inlay hint (10.9).
    cfgInlayHints :: Bool
  }
  deriving (Generic, Show, Eq)

defaultConfig' :: Config
defaultConfig' = Config {cfgInlayHints = True}

instance J.ToJSON Config where
  toJSON c = J.object ["inlayHints" J..= cfgInlayHints c]

-- | A setting left out keeps the value it had; anything but an object
-- is no settings at all.
parseConfigFrom :: Config -> J.Value -> Either Text Config
parseConfigFrom old v = case v of
  J.Object _ -> either (Left . T.pack) Right (J.parseEither parse v)
  _ -> Right old
  where
    parse = J.withObject "lask" $ \o -> do
      hints <- o J..:? "inlayHints"
      pure old {cfgInlayHints = fromMaybe (cfgInlayHints old) hints}

newtype ReactorInput = ReactorAction (IO ())

serve :: IO Int
serve = do
  let stderrLogger :: LogAction IO (WithSeverity T.Text)
      stderrLogger = L.cmap show L.logStringStderr
      clientLogger :: LogAction (LspM Config) (WithSeverity T.Text)
      clientLogger = defaultClientLogger
      dualLogger :: LogAction (LspM Config) (WithSeverity T.Text)
      dualLogger = clientLogger <> L.hoistLogAction liftIO stderrLogger

  rin <- atomically newTChan :: IO (TChan ReactorInput)
  -- What the session compiled, kept while the documents are open.
  cache <- newEditorCache
  runServer $
    ServerDefinition
      { defaultConfig = defaultConfig',
        parseConfig = parseConfigFrom,
        onConfigChange = const refreshInlayHints,
        configSection = "lask",
        doInitialize = \env _ -> forkIO (reactor stderrLogger rin) >> pure (Right env),
        staticHandlers = \_caps -> lspHandlers cache dualLogger rin,
        interpretHandler = \env -> Iso (runLspT env) liftIO,
        options = lspOptions
      }

-- | Ask the editor to ask for the inlay hints again, when it can be
-- asked: a setting that turns them on or off changes them all.
refreshInlayHints :: LspM Config ()
refreshInlayHints = do
  caps <- getClientCapabilities
  let supported = caps ^? LSP.workspace . _Just . LSP.inlayHint . _Just . LSP.refreshSupport . _Just
  case supported of
    Just True -> () <$ sendRequest LSP.SMethod_WorkspaceInlayHintRefresh Nothing (const (pure ()))
    _ -> pure ()

reactor :: L.LogAction IO (WithSeverity T.Text) -> TChan ReactorInput -> IO ()
reactor logger inp = do
  logger <& "Started the reactor" `WithSeverity` Info
  forever $ do
    ReactorAction act <- atomically $ readTChan inp
    act

lspHandlers :: (m ~ LspM Config) => EditorCache -> L.LogAction m (WithSeverity T.Text) -> TChan ReactorInput -> Handlers m
lspHandlers cache logger rin = mapHandlers goReq goNot (handle cache logger) <> exitHandler
  where
    -- The exit notification ends the process, so it is handled here
    -- rather than on the reactor thread: the exit code is that of the
    -- LSP specification, 0 after a shutdown request and 1 without
    -- one. The lsp library's own handler always exits 0.
    exitHandler =
      notificationHandler LSP.SMethod_Exit $ \_ -> do
        shutDown <- isShuttingDown
        liftIO (if shutDown then exitSuccess else exitWith (ExitFailure 1))
    goReq :: forall (a :: LSP.Method LSP.ClientToServer LSP.Request). Handler (LspM Config) a -> Handler (LspM Config) a
    goReq f msg k = do
      env <- getLspEnv
      liftIO $ atomically $ writeTChan rin $ ReactorAction (runLspT env $ f msg k)
    goNot :: forall (a :: LSP.Method LSP.ClientToServer LSP.Notification). Handler (LspM Config) a -> Handler (LspM Config) a
    goNot f msg = do
      env <- getLspEnv
      liftIO $ atomically $ writeTChan rin $ ReactorAction (runLspT env $ f msg)

lspOptions :: Options
lspOptions =
  defaultOptions
    { optTextDocumentSync = Just syncOptions,
      -- A space only brings what a command string offers next
      -- ('completionTriggered'); the rest open a list wherever they
      -- are typed.
      optCompletionTriggerCharacters = Just ['.', '-', '=', '(', ',', ' '],
      optSignatureHelpTriggerCharacters = Just ['(', ','],
      optSignatureHelpRetriggerCharacters = Just ['=']
    }

syncOptions :: LSP.TextDocumentSyncOptions
syncOptions =
  LSP.TextDocumentSyncOptions
    { LSP._openClose = Just True,
      LSP._change = Just LSP.TextDocumentSyncKind_Incremental,
      LSP._willSave = Just False,
      LSP._willSaveWaitUntil = Just False,
      LSP._save = Just $ LSP.InR $ LSP.SaveOptions $ Just False
    }

handle :: (m ~ LspM Config) => EditorCache -> L.LogAction m (WithSeverity T.Text) -> Handlers m
handle cache logger =
  mconcat
    [ notificationHandler LSP.SMethod_Initialized $ \_msg -> do
        logger <& "Processing the Initialized notification" `WithSeverity` Info,
      notificationHandler LSP.SMethod_TextDocumentDidOpen $ sendDocumentDiagnostics cache logger,
      notificationHandler LSP.SMethod_TextDocumentDidChange $ sendDocumentDiagnostics cache logger,
      notificationHandler LSP.SMethod_TextDocumentDidSave $ sendDocumentDiagnostics cache logger,
      requestHandler LSP.SMethod_TextDocumentSemanticTokensFull $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            doc = LSP.toNormalizedUri uri
            path = uriPath uri
        mdoc <- getVirtualFile doc
        case mdoc of
          Just file -> do
            toksE <- liftIO $ semanticTokens cache path (virtualFileText file)
            let emit ts = case makeSemanticTokens defaultSemanticTokensLegend ts of
                  Right ts' -> responder $ Right $ LSP.InL ts'
                  Left t -> responder $ Left $ LSP.TResponseError (LSP.InR LSP.ErrorCodes_InternalError) t Nothing
            either (const (emit [])) emit toksE
          Nothing -> responder $ Left $ LSP.TResponseError (LSP.InR LSP.ErrorCodes_InternalError) "cannot get virtual file" Nothing,
      requestHandler LSP.SMethod_TextDocumentInlayHint $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            doc = LSP.toNormalizedUri uri
            path = uriPath uri
            rng = req ^. LSP.params . LSP.range
        mdoc <- getVirtualFile doc
        case mdoc of
          Nothing -> responder $ Right $ LSP.InR LSP.Null
          Just file -> do
            cfg <- getConfig
            hints <-
              if cfgInlayHints cfg
                then liftIO $ inlayHintsIn cache path (virtualFileText file) rng
                else pure []
            responder $ Right $ LSP.InL hints,
      requestHandler LSP.SMethod_TextDocumentHover $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            doc = LSP.toNormalizedUri uri
            path = uriPath uri
            pos = req ^. LSP.params . LSP.position
        mdoc <- getVirtualFile doc
        case mdoc of
          Nothing -> responder $ Right $ LSP.InR LSP.Null
          Just file -> do
            h <- liftIO $ hoverAt cache path (virtualFileText file) pos
            responder $ Right $ maybe (LSP.InR LSP.Null) LSP.InL h,
      requestHandler LSP.SMethod_TextDocumentCompletion $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            doc = LSP.toNormalizedUri uri
            path = uriPath uri
            pos = req ^. LSP.params . LSP.position
            trigger = req ^. LSP.params . LSP.context >>= (^. LSP.triggerCharacter)
        mdoc <- getVirtualFile doc
        case mdoc of
          Nothing -> responder $ Right $ LSP.InL []
          Just file -> do
            items <- liftIO $ completionTriggered cache trigger path (virtualFileText file) pos
            responder $ Right $ LSP.InL items,
      requestHandler LSP.SMethod_TextDocumentDefinition $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            pos = req ^. LSP.params . LSP.position
        mdoc <- getVirtualFile (LSP.toNormalizedUri uri)
        case mdoc of
          Nothing -> responder $ Right $ LSP.InR $ LSP.InR LSP.Null
          Just file -> do
            locs <- liftIO $ definitionsAt cache (uriPath uri) (virtualFileText file) pos
            responder $ Right $ LSP.InL $ LSP.Definition $ LSP.InR locs,
      requestHandler LSP.SMethod_TextDocumentReferences $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            pos = req ^. LSP.params . LSP.position
            withDecl = req ^. LSP.params . LSP.context . LSP.includeDeclaration
        mdoc <- getVirtualFile (LSP.toNormalizedUri uri)
        case mdoc of
          Nothing -> responder $ Right $ LSP.InR LSP.Null
          Just file -> do
            locs <- liftIO $ referencesFor cache (uriPath uri) (virtualFileText file) pos withDecl
            responder $ Right $ LSP.InL locs,
      requestHandler LSP.SMethod_TextDocumentPrepareRename $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            pos = req ^. LSP.params . LSP.position
        mdoc <- getVirtualFile (LSP.toNormalizedUri uri)
        case mdoc of
          Nothing -> responder $ Right $ LSP.InR LSP.Null
          Just file -> do
            r <- liftIO $ prepareRenameFor cache (uriPath uri) (virtualFileText file) pos
            responder $ case r of
              Left e -> Left (LSP.TResponseError (LSP.InL LSP.LSPErrorCodes_RequestFailed) e Nothing)
              Right (rng, placeholder) ->
                Right $ LSP.InL $ LSP.PrepareRenameResult $ LSP.InR $ LSP.InL $ LSP.PrepareRenamePlaceholder rng placeholder,
      requestHandler LSP.SMethod_TextDocumentRename $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            pos = req ^. LSP.params . LSP.position
            new = req ^. LSP.params . LSP.newName
        mdoc <- getVirtualFile (LSP.toNormalizedUri uri)
        case mdoc of
          Nothing -> responder $ Right $ LSP.InR LSP.Null
          Just file -> do
            r <- liftIO $ renameEdits cache (uriPath uri) (virtualFileText file) pos new
            responder $ case r of
              Left e -> Left (LSP.TResponseError (LSP.InL LSP.LSPErrorCodes_RequestFailed) e Nothing)
              Right edit -> Right (LSP.InL edit),
      requestHandler LSP.SMethod_TextDocumentDocumentSymbol $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
        mdoc <- getVirtualFile (LSP.toNormalizedUri uri)
        case mdoc of
          Nothing -> responder $ Right $ LSP.InR $ LSP.InR LSP.Null
          Just file -> do
            syms <- liftIO $ documentSymbols cache (uriPath uri) (virtualFileText file)
            responder $ Right $ LSP.InR $ LSP.InL syms,
      requestHandler LSP.SMethod_TextDocumentSignatureHelp $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            pos = req ^. LSP.params . LSP.position
        mdoc <- getVirtualFile (LSP.toNormalizedUri uri)
        case mdoc of
          Nothing -> responder $ Right $ LSP.InR LSP.Null
          Just file -> do
            h <- liftIO $ signatureHelpAt cache (uriPath uri) (virtualFileText file) pos
            responder $ Right $ maybe (LSP.InR LSP.Null) LSP.InL h,
      requestHandler LSP.SMethod_TextDocumentCodeAction $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
            diags = req ^. LSP.params . LSP.context . LSP.diagnostics
        mdoc <- getVirtualFile (LSP.toNormalizedUri uri)
        responder . Right . LSP.InL $ case mdoc of
          Nothing -> []
          Just file -> map LSP.InR (quickFixes uri (virtualFileText file) diags),
      requestHandler LSP.SMethod_TextDocumentFormatting $ \req responder -> do
        let uri = req ^. LSP.params . LSP.textDocument . LSP.uri
        mdoc <- getVirtualFile (LSP.toNormalizedUri uri)
        responder . Right . LSP.InL $ case mdoc of
          Nothing -> []
          Just file -> formattingEdits (uriPath uri) (virtualFileText file),
      notificationHandler LSP.SMethod_WorkspaceDidChangeConfiguration $ \_ -> pure (),
      -- What was kept for a document goes when the editor closes it:
      -- otherwise every file opened in a session stays compiled until
      -- the server exits.
      notificationHandler LSP.SMethod_TextDocumentDidClose $ \msg ->
        liftIO (forgetDocument cache (uriPath (msg ^. LSP.params . LSP.textDocument . LSP.uri)))
    ]

sendDocumentDiagnostics ::
  (m ~ LspM Config, LSP.HasUri a1 Uri, LSP.HasTextDocument a2 a1, LSP.HasParams s a2) =>
  EditorCache ->
  L.LogAction m (WithSeverity T.Text) ->
  s ->
  LspT Config IO ()
sendDocumentDiagnostics cache logger msg = do
  let uri = msg ^. LSP.params . LSP.textDocument . LSP.uri
      doc = LSP.toNormalizedUri uri
      path = uriPath uri
  logger <& ("Publishing diagnostics for: " <> T.pack (show doc)) `WithSeverity` Info
  mdoc <- getVirtualFile doc
  case mdoc of
    Just file -> do
      (ds, projectDs) <- liftIO $ documentDiagnostics cache path (virtualFileText file)
      sendDiagnostics doc (Just $ virtualFileVersion file) ds
      -- What is wrong in the project file is shown there, and cleared
      -- there once it is fixed (spec 5).
      let project = takeDirectory path </> defaultDepsFileName
      sendDiagnostics (LSP.toNormalizedUri (LSP.filePathToUri project)) Nothing projectDs
    Nothing -> sendDiagnostics doc Nothing []

-- | What the editor shows for a document: its errors, or, when it is
-- valid, the advisories found in it (spec 14.2) as warnings.
--
-- The second list is for the project file: a @confirm@ entry that no
-- longer refers to the program is reported where it is written.
documentDiagnostics :: EditorCache -> FilePath -> Text -> IO ([LSP.Diagnostic], [LSP.Diagnostic])
documentDiagnostics cache path src = do
  r <- compileText cache path src
  pure . over _1 (map (LSP.range %~ rangeToUtf16 (docLines src))) $ case r of
    Left ds ->
      let (inProject, inModule) = partition inProjectFile ds
       in (map placed inModule, map errorDiagnostic inProject)
    Right c ->
      ( [ advisoryDiagnostic a
        | a <- cpAdvisories (compiledCore c),
          S.Span (S.Position inFile _ _) _ <- [D.advSpan a],
          inFile == path
        ],
        []
      )
  where
    inProjectFile d = case D.diagSpan d of
      S.Span (S.Position inFile _ _) _ -> takeFileName inFile == defaultDepsFileName
      S.NoSpan -> False
    -- An error in a module this one imports is shown at the start of
    -- the document, where it cannot be taken for one in this text; its
    -- message names the file and the position.
    placed d = case D.diagSpan d of
      S.Span (S.Position inFile _ _) _
        | normalise inFile /= normalise path -> errorDiagnostic d & LSP.range .~ toRange S.NoSpan
      _ -> errorDiagnostic d

-- | The filesystem path of a document URI. Imports and the
-- environment definition file resolve relative to this path, so the
-- @file://@ scheme must be stripped; the raw URI text is only a
-- fallback for non-file schemes.
-- | The edit that formats a document (spec 11.11): the whole text
-- replaced, or nothing when it is formatted already or does not parse,
-- whose diagnostics the editor shows anyway.
formattingEdits :: FilePath -> Text -> [LSP.TextEdit]
formattingEdits path src = case formatSource path src of
  Right out | out /= src -> [LSP.TextEdit whole out]
  _ -> []
  where
    ls = T.splitOn "\n" src
    -- Positions count UTF-16 code units.
    width :: Text -> Int
    width = sum . map (\c -> if fromEnum c > 0xFFFF then 2 else 1) . T.unpack
    whole =
      LSP.Range
        (LSP.Position 0 0)
        (LSP.Position (fromIntegral (length ls - 1)) (fromIntegral (width (last ls))))

uriPath :: Uri -> FilePath
uriPath uri = maybe (T.unpack (getUri uri)) id (uriToFilePath uri)

sendDiagnostics :: LSP.NormalizedUri -> Maybe Int32 -> [LSP.Diagnostic] -> LspM Config ()
sendDiagnostics fileUri version diags =
  publishDiagnostics 100 fileUri version (partitionBySource diags)

errorDiagnostic :: D.Diagnostic -> LSP.Diagnostic
errorDiagnostic d =
  LSP.Diagnostic
    (toRange (D.diagSpan d))
    (Just LSP.DiagnosticSeverity_Error)
    (Just (LSP.InR (codeText (D.diagCode d))))
    Nothing
    (Just "lask")
    (T.pack $ pretty d)
    Nothing
    (Just [])
    -- The correction candidates, for 'quickFixes' to offer (spec 14.3).
    (if null (D.diagSuggestions d) then Nothing else Just (J.toJSON (D.diagSuggestions d)))

advisoryDiagnostic :: D.Advisory -> LSP.Diagnostic
advisoryDiagnostic a =
  LSP.Diagnostic
    (toRange (D.advSpan a))
    (Just LSP.DiagnosticSeverity_Warning)
    (Just (LSP.InR (advisoryText (D.advCode a))))
    Nothing
    (Just "lask")
    (D.advMessage a)
    Nothing
    (Just [])
    Nothing

-- | A quick fix for each correction candidate a diagnostic carries
-- (spec 14.3): replace the misspelt name with it. Offered only where
-- the diagnostic's range holds the name alone, so that the edit cannot
-- take anything else with it; a keyword argument's range, for one,
-- covers its value too.
quickFixes :: LSP.Uri -> Text -> [LSP.Diagnostic] -> [LSP.CodeAction]
quickFixes uri src diags =
  [ LSP.CodeAction
      { LSP._title = "Change to '" <> s <> "'",
        LSP._kind = Just LSP.CodeActionKind_QuickFix,
        LSP._diagnostics = Just [d],
        LSP._isPreferred = Just (i == 0),
        LSP._disabled = Nothing,
        LSP._edit =
          Just
            LSP.WorkspaceEdit
              { LSP._changes = Just (Map.singleton uri [LSP.TextEdit (d ^. LSP.range) s]),
                LSP._documentChanges = Nothing,
                LSP._changeAnnotations = Nothing
              },
        LSP._command = Nothing,
        LSP._data_ = Nothing
      }
  | d <- diags,
    d ^. LSP.source == Just "lask",
    Just (J.Success ss) <- [J.fromJSON <$> d ^. LSP.data_],
    isName (rangeText (rangeFromUtf16 (docLines src) (d ^. LSP.range))),
    (i, s) <- zip [0 :: Int ..] ss
  ]
  where
    rangeText (LSP.Range (Position l1 c1) (Position l2 c2))
      | l1 == l2,
        Just line <- listToMaybe (drop (fromIntegral l1) (T.lines src)) =
          Just (T.take (fromIntegral c2 - fromIntegral c1) (T.drop (fromIntegral c1) line))
      | otherwise = Nothing
    isName (Just t) = not (T.null t) && T.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c == '_') t
    isName Nothing = False

-- | Semantic token atoms from the lexer: comments (collected on the
-- side), interpolation contents (nested token streams inside string
-- and command tokens, recursively), and command heads (@$@\/@$1@\/
-- @$2@\/@$*@) as function tokens.
-- | Semantic tokens for a document, including the layer that only
-- elaboration knows: the command words that carry a command
-- expression's environment (spec 10.9). They are reported as
-- references, not as part of the command string, so a reader can see
-- which word decides where the line runs — and a line where none
-- lights up is one with no environment.
--
-- The spans come from the same table and the same procedure as
-- dispatch, never from a second matcher of the editor's own.
semanticTokens :: EditorCache -> FilePath -> Text -> IO (Either Text [SemanticTokenAbsolute])
semanticTokens cache path src = do
  partial <- compileTextPartial cache path src
  let wordSpans = maybe [] commandWordSpans (partialCore partial)
  pure (lexSemanticTokensWith wordSpans path src)
  where
    commandWordSpans core =
      [Tok.spannedSpan w | cu <- cpCommandUses core, w <- cuWords cu]

lexSemanticTokens :: String -> Text -> Either Text [SemanticTokenAbsolute]
lexSemanticTokens = lexSemanticTokensWith []

lexSemanticTokensWith :: [S.Span] -> String -> Text -> Either Text [SemanticTokenAbsolute]
lexSemanticTokensWith commandWordSpans fileName src = map inUtf16 <$> inCharacters
  where
    ls = docLines src
    inUtf16 (SemanticTokenAbsolute l c n typ mods) =
      let Position _ c' = toUtf16 ls (Position l c)
          Position _ e' = toUtf16 ls (Position l (c + n))
       in SemanticTokenAbsolute l c' (e' - c') typ mods
    inCharacters = lexSemanticTokensIn commandWordSpans fileName src

lexSemanticTokensIn :: [S.Span] -> String -> Text -> Either Text [SemanticTokenAbsolute]
lexSemanticTokensIn commandWordSpans fileName src =
  case lexTokensWithComments fileName src of
    Left e -> Left $ T.pack $ pretty e
    Right (ts, comments) ->
      let wheres = whereSpans ts
          onSpans = commandOnSpans ts <> withinSpans ts <> wheres
          keywordOn (sp, typ)
            | sp `elem` onSpans = (sp, SemanticTokenTypes_Keyword)
            | otherwise = (sp, typ)
          atoms =
            map keywordOn (concatMap flattenToken ts)
              <> [(sp, SemanticTokenTypes_Keyword) | sp <- assumedMarks wheres ts]
              <> [(c, SemanticTokenTypes_Comment) | c <- comments]
          sorted = sortOn (spanStart . fst) atoms
       in Right (join (map toAbsolutes sorted))
  where
    -- @on@ and @schema@ are keywords only where a command declaration
    -- puts them (spec ch. 5), and identifiers everywhere else. The braces
    -- around the command words make that position lexical: @command@,
    -- @{@, the words, @}@, and then @on@.
    commandOnSpans = go
      where
        go (Tok.Spanned _ (Tok.TKw Tok.KCommand) : Tok.Spanned _ Tok.TLBrace : rest) =
          case dropWhile (not . closesWords) rest of
            _ : Tok.Spanned sp (Tok.TLowerId "on") : rest' -> sp : schema rest'
            rest' -> go rest'
        go (_ : rest) = go rest
        go [] = []
        closesWords (Tok.Spanned _ t) = t == Tok.TRBrace

        -- @schema@ follows the environment expression, so it is the
        -- first @schema@ outside brackets after @on@ that is not the
        -- expression itself or a field of it.
        schema (first : rest) = walk (depth (0 :: Int) (Tok.spannedValue first)) first rest
          where
            walk _ _ [] = []
            walk d prev (t@(Tok.Spanned sp tok) : more) = case tok of
              Tok.TLowerId "schema"
                | d == 0, Tok.spannedValue prev /= Tok.TDot -> sp : go more
              Tok.TNewline | d == 0 -> go more
              _ -> walk (depth d tok) t more
            depth d tok
              | tok `elem` [Tok.TLParen, Tok.TLBracket, Tok.TLBrace] = d + 1
              | tok `elem` [Tok.TRParen, Tok.TRBracket, Tok.TRBrace] = max 0 (d - 1)
              | otherwise = d
        schema [] = []

    -- @within@ is a keyword only directly before the brace of an
    -- access constraint, or the name of one (spec 3.3, 5), @access@
    -- only before the name it declares, and @class@ and @instance@
    -- only before the class they declare or are of (4.6): no
    -- identifier stands there, since a name is never followed by @{@
    -- or by another name.
    withinSpans toks =
      [ sp
      | (prev, Tok.Spanned sp (Tok.TLowerId w), next : after) <- zip3 (Nothing : map Just toks) toks (drop 1 (tails toks)),
        fmap Tok.spannedValue prev /= Just Tok.TDot,
        case (w, Tok.spannedValue next, map Tok.spannedValue (take 1 after)) of
          ("within", Tok.TLBrace, _) -> True
          ("within", Tok.TUpperId _, _) -> True
          ("within", Tok.TLowerId _, [Tok.TDot]) -> True
          ("access", Tok.TUpperId _, _) -> True
          ("class", Tok.TLowerId _, _) -> True
          ("instance", Tok.TLowerId _, _) -> True
          _ -> False
      ]

    -- @where@ is a keyword only directly after the type of an
    -- annotation or of a type alias (spec 3.3, 4.7). A type ends in an
    -- upper-case name, or in the @>@ that closes the arguments of one;
    -- in an expression no identifier follows an upper-case name, and a
    -- @>@ there is a comparison, with no @<@ after an upper-case name to
    -- close. A @>>@ is two closing brackets, as the parser reads it.
    -- A @where@ that begins the line after a type refines it too,
    -- unless an @=@ or a @:@ follows it (past a @!!@), which declares
    -- a value named @where@, as the layout reads it (6.5).
    whereSpans toks =
      [ sp
      | (before, Tok.Spanned sp (Tok.TLowerId "where"), after) <- zip3 (inits vals) toks (drop 1 (tails vals)),
        refines (reverse before) after
      ]
      where
        vals = map Tok.spannedValue toks
        refines rev after = case rev of
          Tok.TNewline : rest -> endsType (dropWhile (== Tok.TNewline) rest) && take 1 (unmarked after) `notElem` [[Tok.TAssign], [Tok.TColon]]
          _ -> endsType rev
        unmarked (Tok.TBangBang : more) = more
        unmarked more = more
        endsType rev = case rev of
          Tok.TUpperId _ : _ -> True
          Tok.TOp Tok.OpGt : rest -> closes (1 :: Int) rest
          Tok.TOp Tok.OpCompR : rest -> closes (2 :: Int) rest
          _ -> False
        closes depth rev = case rev of
          [] -> False
          Tok.TOp Tok.OpGt : rest -> closes (depth + 1) rest
          Tok.TOp Tok.OpCompR : rest -> closes (depth + 2) rest
          Tok.TOp Tok.OpLt : rest
            | depth == 1 -> case rest of
                Tok.TUpperId _ : _ -> True
                _ -> False
            | otherwise -> closes (depth - 1) rest
          t : rest
            | t `elem` [Tok.TAssign, Tok.TLBrace, Tok.TRBrace, Tok.TNewline] -> False
            | otherwise -> closes depth rest

    -- The @!!@ that makes a refinement assumed (spec 4.7) is part of
    -- its keyword, @where!!@, wherever it follows the @where@.
    assumedMarks wheres toks =
      [ sp
      | (Tok.Spanned w _, next) <- zip toks (drop 1 (tails toks)),
        w `elem` wheres,
        Tok.Spanned sp Tok.TBangBang : _ <- [dropWhile ((== Tok.TNewline) . Tok.spannedValue) next]
      ]

    spanStart (S.Span s _) = Just s
    spanStart S.NoSpan = Nothing

    -- The protocol has no multi-line tokens; split them per line.
    toAbsolutes :: (S.Span, SemanticTokenTypes) -> [SemanticTokenAbsolute]
    toAbsolutes (sp, typ) =
      [ SemanticTokenAbsolute
          (fromIntegral $ l - 1)
          (fromIntegral $ c1 - 1)
          (fromIntegral $ c2 - c1)
          typ
          []
      | (l, c1, c2) <- splitSpanLines sp,
        c2 > c1
      ]

    splitSpanLines (S.Span (S.Position _ l1 c1) (S.Position _ l2 c2))
      | l1 == l2 = [(l1, c1, c2)]
      | otherwise =
          [ (l, s, e)
          | l <- [l1 .. l2],
            let s = if l == l1 then c1 else 1,
            let e = if l == l2 then c2 else lineLength l + 1
          ]
    splitSpanLines S.NoSpan = []

    lineLength l = case drop (l - 1) srcLines of
      (x : _) -> T.length x
      [] -> 0

    srcLines = T.splitOn "\n" src

    charAt l c = case drop (l - 1) srcLines of
      (x : _) | c >= 1 && c <= T.length x -> Just (T.index x (c - 1))
      _ -> Nothing

    flattenToken :: Tok.Spanned Tok.Token -> [(S.Span, SemanticTokenTypes)]
    flattenToken (Tok.Spanned sp t) = case t of
      Tok.TString strParts ->
        carve sp SemanticTokenTypes_String (partAtoms strParts)
      Tok.TCommand _ env cmdParts -> command False env cmdParts
      Tok.TBracedCommand _ env cmdParts -> command True env cmdParts
      _ -> case toSemanticTokenTypes t of
        Just typ -> [(sp, typ)]
        Nothing -> []
      where
        -- Only the shell text is string text: the @[env]@ brackets and
        -- the braces of @${ ... }@ are left as plain punctuation.
        command braced env cmdParts =
          let headLen = case sp of
                S.Span (S.Position _ l c) _
                  | maybe False (`elem` ("12*" :: String)) (charAt l (c + 1)) -> 2
                _ -> 1
              (headSpan, restSpan) = splitSpanAt sp headLen
              envToks = fromMaybe [] env
              afterEnv = case (restSpan, env) of
                (S.Span (S.Position f l c) _, Just _) ->
                  let envEnd = case [e | Tok.Spanned (S.Span _ e) _ <- envToks] of
                        [] -> S.Position f l (c + 1)
                        es -> maximum es
                   in nextAfter (== ']') envEnd
                (S.Span s _, Nothing) -> Just s
                _ -> Nothing
              bodySpan = case (restSpan, afterEnv) of
                (S.Span _ e@(S.Position f l c), Just s)
                  | braced -> case nextAfter (== '{') s of
                      Just open | open < S.Position f l (c - 1) -> S.Span open (S.Position f l (c - 1))
                      _ -> restSpan
                  | otherwise -> S.Span s e
                _ -> restSpan
              nested =
                partAtoms cmdParts
                  <> [ (ws, SemanticTokenTypes_Function)
                     | ws <- commandWordSpans,
                       spanWithin ws sp
                     ]
           in (headSpan, SemanticTokenTypes_Function)
                : concatMap flattenToken envToks
                  <> carve bodySpan SemanticTokenTypes_String nested

    -- The position just past the first character on the same line, at
    -- or after @p@, that satisfies the predicate.
    nextAfter :: (Char -> Bool) -> S.Position -> Maybe S.Position
    nextAfter p (S.Position f l c) = case charAt l c of
      Just ch
        | p ch -> Just (S.Position f l (c + 1))
        | otherwise -> nextAfter p (S.Position f l (c + 1))
      Nothing -> Nothing

    partAtoms = concatMap partAtom
    partAtom (Tok.Chunk _ _) = []
    partAtom (Tok.Interp toks) = concatMap flattenToken toks
    partAtom (Tok.RawInterp toks) = concatMap flattenToken toks

    spanWithin (S.Span a b) (S.Span outerS outerE) = a >= outerS && b <= outerE
    spanWithin _ _ = False

    splitSpanAt (S.Span s@(S.Position f l c) e) n =
      let mid = S.Position f l (c + n)
       in (S.Span s mid, S.Span mid e)
    splitSpanAt S.NoSpan _ = (S.NoSpan, S.NoSpan)

    -- Fill the outer span with background segments of the given type
    -- around the (non-overlapping) nested atoms.
    carve :: S.Span -> SemanticTokenTypes -> [(S.Span, SemanticTokenTypes)] -> [(S.Span, SemanticTokenTypes)]
    carve S.NoSpan _ atoms = atoms
    carve (S.Span outerS outerE) typ atoms =
      let positioned = sortOn fst [(s, a) | a@(S.Span s _, _) <- atoms]
          go cur [] = [(S.Span cur outerE, typ) | cur < outerE]
          go cur ((as, (S.Span _ ae, _)) : rest) =
            [(S.Span cur as, typ) | cur < as] <> go (max cur ae) rest
          go cur ((_, (S.NoSpan, _)) : rest) = go cur rest
       in go outerS positioned <> map snd positioned

    toSemanticTokenTypes :: Tok.Token -> Maybe SemanticTokenTypes
    toSemanticTokenTypes t = case t of
      Tok.TUpperId _ -> Just SemanticTokenTypes_Type
      Tok.TOp _ -> Just SemanticTokenTypes_Operator
      Tok.TLowerId _ -> Just SemanticTokenTypes_Variable
      Tok.TKw _ -> Just SemanticTokenTypes_Keyword
      Tok.TNull -> Just SemanticTokenTypes_Macro
      Tok.TBool _ -> Just SemanticTokenTypes_Macro
      Tok.TNumber _ -> Just SemanticTokenTypes_Number
      Tok.TRawString _ -> Just SemanticTokenTypes_String
      Tok.TEnvHead _ -> Just SemanticTokenTypes_Macro
      _ -> Nothing

toRange :: S.Span -> Range
toRange (S.Span (S.Position _ l1 c1) (S.Position _ l2 c2)) =
  mkRange
    (fromIntegral l1 - 1)
    (fromIntegral c1 - 1)
    (fromIntegral l2 - 1)
    (fromIntegral c2 - 1)
toRange S.NoSpan = Range (Position 0 0) (Position 0 0)

-- Positions -------------------------------------------------------------------

-- | The protocol counts the character of a position in UTF-16 code
-- units, and a column (spec 14) in characters. They differ only at a
-- character outside the Basic Multilingual Plane, which is two units.
-- Everything in this module but the exported functions works in
-- characters; those convert what comes in and what goes out.
newtype DocLines = DocLines [Text]

docLines :: Text -> DocLines
docLines = DocLines . T.splitOn "\n"

lineOf :: DocLines -> UInt -> Text
lineOf (DocLines ls) l = fromMaybe "" (listToMaybe (drop (fromIntegral l) ls))

utf16Width :: Text -> Int
utf16Width = T.foldl' (\n c -> n + unitsOf c) 0

unitsOf :: Char -> Int
unitsOf c = if fromEnum c > 0xFFFF then 2 else 1

-- | A position counted in characters, as the protocol counts it. One
-- past the end of its line keeps its distance from the end.
toUtf16 :: DocLines -> Position -> Position
toUtf16 ls (Position l c) =
  let ln = lineOf ls l
      n = fromIntegral c
   in Position l (fromIntegral (utf16Width (T.take n ln) + max 0 (n - T.length ln)))

-- | A position the protocol gives, counted in characters. A position
-- inside a character of two units is that character's.
fromUtf16 :: DocLines -> Position -> Position
fromUtf16 ls (Position l u) = Position l (fromIntegral (go 0 0 (T.unpack (lineOf ls l))))
  where
    target = fromIntegral u :: Int
    go :: Int -> Int -> String -> Int
    go i n _ | n >= target = i
    go i n (c : cs)
      | n + unitsOf c > target = i
      | otherwise = go (i + 1) (n + unitsOf c) cs
    go i n [] = i + (target - n)

rangeToUtf16 :: DocLines -> Range -> Range
rangeToUtf16 ls (Range a b) = Range (toUtf16 ls a) (toUtf16 ls b)

rangeFromUtf16 :: DocLines -> Range -> Range
rangeFromUtf16 ls (Range a b) = Range (fromUtf16 ls a) (fromUtf16 ls b)

-- Definition ----------------------------------------------------------------

-- | Where the name at a document position is declared (go to
-- definition), in this document or in any module the program loads.
definitionsAt :: EditorCache -> FilePath -> Text -> Position -> IO [LSP.Location]
definitionsAt cache path src pos = do
  let Position l c = fromUtf16 (docLines src) pos
  targets <- definitionAt cache path src (fromIntegral l + 1) (fromIntegral c + 1)
  pure
    [ LSP.Location
        (LSP.filePathToUri (targetPath t))
        (rangeToUtf16 (docLines (targetSource t)) (toRange (targetSpan t)))
    | t <- targets
    ]

-- | Every place the name at a document position is referred to, in
-- any module of the program, and its declaration when asked for.
referencesFor :: EditorCache -> FilePath -> Text -> Position -> Bool -> IO [LSP.Location]
referencesFor cache path src pos withDecl = do
  let Position l c = fromUtf16 (docLines src) pos
  map location <$> referencesAt cache path src (fromIntegral l + 1) (fromIntegral c + 1) withDecl

location :: Target -> LSP.Location
location t =
  LSP.Location
    (LSP.filePathToUri (targetPath t))
    (rangeToUtf16 (docLines (targetSource t)) (toRange (targetSpan t)))

-- | The range a rename at a document position rewrites, with the name
-- there, or why nothing there can be renamed.
prepareRenameFor :: EditorCache -> FilePath -> Text -> Position -> IO (Either Text (LSP.Range, Text))
prepareRenameFor cache path src pos = do
  let Position l c = fromUtf16 (docLines src) pos
  r <- prepareRenameAt cache path src (fromIntegral l + 1) (fromIntegral c + 1)
  pure (fmap (\(sp, n) -> (rangeToUtf16 (docLines src) (toRange sp), n)) r)

-- | The edits of a rename, in every module of the project that writes
-- the name, or why it is refused.
renameEdits :: EditorCache -> FilePath -> Text -> Position -> Text -> IO (Either Text LSP.WorkspaceEdit)
renameEdits cache path src pos new = do
  let Position l c = fromUtf16 (docLines src) pos
  r <- renameAt cache path src (fromIntegral l + 1) (fromIntegral c + 1) new
  pure $ do
    files <- r
    pure
      LSP.WorkspaceEdit
        { LSP._changes =
            Just $
              Map.fromList
                [ ( LSP.filePathToUri file,
                    [LSP.TextEdit (rangeToUtf16 (docLines text) (toRange sp)) new | sp <- sps]
                  )
                | (file, text, sps) <- files
                ],
          LSP._documentChanges = Nothing,
          LSP._changeAnnotations = Nothing
        }

-- | The outline of a document.
documentSymbols :: EditorCache -> FilePath -> Text -> IO [LSP.DocumentSymbol]
documentSymbols cache path src = map symbol <$> outlineOf cache path src
  where
    ls = docLines src
    symbol o =
      LSP.DocumentSymbol
        { LSP._name = if T.null (olName o) then "_" else olName o,
          LSP._detail = olDetail o,
          LSP._kind = kind (olKind o),
          LSP._tags = Nothing,
          LSP._deprecated = Nothing,
          LSP._range = rangeToUtf16 ls (toRange (olSpan o)),
          LSP._selectionRange = rangeToUtf16 ls (toRange (olNameSpan o)),
          LSP._children = if null (olChildren o) then Nothing else Just (map symbol (olChildren o))
        }
    kind k = case k of
      KValue -> LSP.SymbolKind_Variable
      KFunction -> LSP.SymbolKind_Function
      KType -> LSP.SymbolKind_Interface
      KAccess -> LSP.SymbolKind_Constant
      KClass -> LSP.SymbolKind_Class
      KInstance -> LSP.SymbolKind_Object
      KMethod -> LSP.SymbolKind_Method
      KCommand -> LSP.SymbolKind_Event
      KNamespace -> LSP.SymbolKind_Module

-- | The signature of the call whose arguments the cursor is in.
signatureHelpAt :: EditorCache -> FilePath -> Text -> Position -> IO (Maybe LSP.SignatureHelp)
signatureHelpAt cache path src pos = do
  let Position l c = fromUtf16 (docLines src) pos
  fmap help <$> signatureAt cache path src (fromIntegral l) (fromIntegral c)
  where
    help sig =
      LSP.SignatureHelp
        { LSP._signatures =
            [ LSP.SignatureInformation
                { LSP._label = sigLabel sig,
                  LSP._documentation = LSP.InR . LSP.MarkupContent LSP.MarkupKind_Markdown <$> sigDoc sig,
                  LSP._parameters =
                    Just
                      [ LSP.ParameterInformation (LSP.InR (fromIntegral a, fromIntegral b)) Nothing
                      | (a, b) <- sigParams sig
                      ],
                  LSP._activeParameter = LSP.InL . fromIntegral <$> sigActive sig
                }
            ],
          LSP._activeSignature = Just 0,
          LSP._activeParameter = LSP.InL . fromIntegral <$> sigActive sig
        }

-- Hover -----------------------------------------------------------------------

-- | The environment dispatch derived, shown in the notation the author
-- would have written: @$[#node:20.20.2-alpine3.23] cd web && npm ci@,
-- with the bracket inserted right after the @$@.
--
-- Only a command expression carrying no environment specification gets
-- one. Dispatch derives an environment that appears nowhere in such a
-- line, so without this a reader — or a diff — cannot see where the
-- command runs; a line that already has @$[...]@ says where it runs,
-- and a second bracket in front of the first would only be noise.
--
-- The command word that selected it is not repeated in the label: it is
-- already highlighted as the reference it is.
inlayHintsIn :: EditorCache -> FilePath -> Text -> LSP.Range -> IO [LSP.InlayHint]
inlayHintsIn cache path src (LSP.Range (Position startLine _) (Position endLine _)) = do
  partial <- compileTextPartial cache path src
  pure . map (LSP.position %~ toUtf16 (docLines src)) $ case partialCore partial of
    Nothing -> []
    Just core -> mapMaybe hint (cpCommandUses core)
  where
    srcLines = T.lines src

    -- The environment specification stands right after the `$` and its
    -- stream selector, if any (spec 6.6).
    headWidth l c = case charAt l (c + 1) of
      Just ch | ch `elem` ("12*" :: String) -> 2
      _ -> 1

    charAt l c = case drop (l - 1) srcLines of
      (x : _) | c >= 1 && c <= T.length x -> Just (T.index x (c - 1))
      _ -> Nothing

    hint cu = case (cuSpan cu, cuEnv cu) of
      (S.Span (S.Position f l c) _, Just env)
        | normalise f == normalise path,
          let line = fromIntegral (l - 1),
          line >= startLine && line <= endLine ->
            Just
              LSP.InlayHint
                { LSP._position = Position line (fromIntegral (c - 1 + headWidth l c)),
                  LSP._label = LSP.InL ("[" <> env <> "]"),
                  LSP._kind = Nothing,
                  LSP._textEdits = Nothing,
                  LSP._tooltip = Nothing,
                  LSP._paddingLeft = Nothing,
                  LSP._paddingRight = Nothing,
                  LSP._data_ = Nothing
                }
      _ -> Nothing

-- | Hover information for a document position: the type of the name
-- under the cursor (name references recorded during elaboration, or
-- the declaration name itself), plus the comment block directly above
-- the referenced declaration as documentation.
hoverAt :: EditorCache -> FilePath -> Text -> Position -> IO (Maybe Hover)
hoverAt cache path src pos =
  fmap (LSP.range . _Just %~ rangeToUtf16 ls) <$> hoverAtChar cache path src (fromUtf16 ls pos)
  where
    ls = docLines src

hoverAtChar :: EditorCache -> FilePath -> Text -> Position -> IO (Maybe Hover)
hoverAtChar cache path src (Position pl pc) = do
  r <- compileText cache path src
  case r of
    Left _ -> pure Nothing
    Right compiled -> do
      let line = fromIntegral pl + 1
          col = fromIntegral pc + 1
          core = compiledCore compiled
          hits =
            [ hi
            | hi <- cpHover core,
              spanContains (hiSpan hi) line col
            ]
      case (schemaHoverAt core path line col, hits) of
        (Just h, _) -> pure (Just h)
        (Nothing, []) -> declNameHover compiled path src line col
        (Nothing, _) -> do
          let hi = minimumBy (comparing (spanSize . hiSpan)) hits
          case hiBuiltin hi of
            Just bn -> do
              let docs = renderBuiltinDoc <$> Map.lookup bn builtinDocs
                  shown = hiName hi <> builtinTypeParams bn (hiType hi)
              pure (Just (mkHover shown (renderType (hiType hi)) docs (hiSpan hi)))
            Nothing -> do
              docs <- withConfirmNote compiled (hiDecl hi) <$> declDocs compiled path src (hiDecl hi)
              let shown = hiName hi <> typeParamsOf compiled (hiDecl hi)
              -- A refined type with its predicates as written (spec 4.7).
              pure (Just (mkHover shown (renderRefinedType (hiType hi) (hiContract hi)) docs (hiSpan hi)))
  where
    spanContains (S.Span (S.Position f l1 c1) (S.Position _ l2 c2)) line col =
      normalise f == normalise path
        && (line, col) >= (l1, c1)
        && (line, col) < (l2, c2)
    spanContains S.NoSpan _ _ = False

    spanSize (S.Span (S.Position _ l1 c1) (S.Position _ l2 c2)) = (l2 - l1, c2 - c1)
    spanSize S.NoSpan = (maxBound, maxBound)

    -- Hovering the declaration name itself (the definition site is
    -- not a reference, so it is not in the hover records). Only a name
    -- in declaration position counts: at the start of a line, or after
    -- a leading @export@ / @internal@ marker. Any other word sharing a
    -- declaration's name (an object key, a field) is not that
    -- declaration.
    declNameHover compiled docPath docSrc line col =
      case lexTokens docPath docSrc of
        Left _ -> pure Nothing
        Right ts -> do
          let core = compiledCore compiled
              entry = cpEntry core
              named =
                [ (sp, n)
                | (prev, Tok.Spanned sp (Tok.TLowerId n)) <- zip (Nothing : map Just ts) ts,
                  spanContains sp line col,
                  declPosition prev sp
                ]
          case named of
            ((sp, n) : _) -> case Map.lookup (entry, n) (cpDecls core) of
              Just cd -> do
                docs <- withConfirmNote compiled (Just (entry, n)) <$> declDocs compiled docPath docSrc (Just (entry, n))
                pure (Just (mkHover n (renderRefinedType (cdType cd) (declContract cd)) docs sp))
              Nothing -> pure Nothing
            [] -> pure Nothing

    declPosition prev sp = case (prev, sp) of
      (_, S.Span (S.Position _ _ 1) _) -> True
      (Just (Tok.Spanned (S.Span (S.Position _ kl kc) _) (Tok.TKw k)), S.Span (S.Position _ l _) _) ->
        k `elem` [Tok.KExport, Tok.KInternal] && kl == l && kc == 1
      _ -> False

-- | A declaration's hover documentation, with the confirmation the
-- project file asks for before it runs, when it does (spec 5).
withConfirmNote :: Compiled -> Maybe (FilePath, Text) -> Maybe Text -> Maybe Text
withConfirmNote compiled key docs = case key >>= ruleFor (compiledProgram compiled) (compiledScopes compiled) of
  Nothing -> docs
  Just (_, rule) ->
    let note = "**Confirmation:** " <> describeRule rule <> " (`lask.json`)"
     in Just (maybe note (<> "\n\n" <> note) docs)

-- | Hover on a word of a command string checked against a command
-- schema (spec appendix A): the command, option, value or subcommand it is,
-- with what the schema says of it.
schemaHoverAt :: CoreProgram -> FilePath -> Int -> Int -> Maybe Hover
schemaHoverAt core path line col =
  listToMaybe $
    [ markdownHover (swSpan n) ("`" <> suWord su <> "` — command" <> maybe "" ("\n\n" <>) (spDescription (schRoot (suSchema su))))
    | su <- cpSchemaUses core,
      let n = scName (suCommand su),
      inSpan path (swSpan n) line col
    ]
      <> [ markdownHover (swSpan w) (describeRole (suSchema su) (suWord su) r)
         | su <- cpSchemaUses core,
           (w, r) <- wkRoles (walkCommand (suSchema su) (suWord su) (scArgs (suCommand su))),
           inSpan path (swSpan w) line col
         ]

markdownHover :: S.Span -> Text -> Hover
markdownHover sp body =
  Hover (LSP.InL (LSP.MarkupContent LSP.MarkupKind_Markdown body)) (Just (toRange sp))

-- | Whether a 1-based line and column fall in a span of this file.
inSpan :: FilePath -> S.Span -> Int -> Int -> Bool
inSpan path (S.Span (S.Position f l1 c1) (S.Position _ l2 c2)) line col =
  normalise f == normalise path && (line, col) >= (l1, c1) && (line, col) < (l2, c2)
inSpan _ S.NoSpan _ _ = False

mkHover :: Text -> Text -> Maybe Text -> S.Span -> Hover
mkHover name typeText docs sp =
  Hover
    (LSP.InL (LSP.MarkupContent LSP.MarkupKind_Markdown (hoverMarkdown name typeText docs)))
    (Just (toRange sp))

-- | The markdown body of a hover: a code block with @name: Type@,
-- followed by the declaration's documentation comment when present.
hoverMarkdown :: Text -> Text -> Maybe Text -> Text
hoverMarkdown name typeText docs =
  "```lask\n"
    <> name
    <> ": "
    <> typeText
    <> "\n```"
    <> maybe "" ("\n\n---\n\n" <>) docs

-- | The type parameters of a builtin, as they would be written on a
-- declaration, with their bounds: @\<T, U\>@ for @map@,
-- @\<T: orderable\>@ for @sort@. Only while the recorded type is
-- still the scheme itself; a reference instantiated by its expected
-- type (spec 4.4) has none left.
builtinTypeParams :: Text -> Type -> Text
builtinTypeParams bn t = case Map.lookup bn builtinSchemes of
  Just sch
    | not (null (schemeVars sch)),
      schemeType sch == t ->
        "<"
          <> T.intercalate
            ", "
            [v <> maybe "" ((": " <>) . renderBound) (Map.lookup v (schemeBounds sch)) | v <- schemeVars sch]
          <> ">"
  _ -> ""

-- | The documentation of a declaration: the contiguous block of
-- comments directly above it, with comment markers stripped.
-- | The binder of a declaration that has type parameters, as it is
-- written (spec 4.2, 11.6): @\<T\>@ for @first\<T\>@, empty otherwise.
typeParamsOf :: Compiled -> Maybe (FilePath, Text) -> Text
typeParamsOf _ Nothing = ""
typeParamsOf compiled (Just (declPath, name)) =
  case [ tps
       | lm <- maybeToList (Map.lookup key modules),
         AST.Decl _ (AST.DFunction n tps _ _ _ _) <- AST.moduleDecls (lmModule lm),
         n == name,
         not (null tps)
       ] of
    (tps : _) -> AST.renderTypeParams tps
    [] -> ""
  where
    modules = progModules (compiledProgram compiled)
    key = case [k | k <- Map.keys modules, normalise k == normalise declPath] of
      (k : _) -> k
      [] -> declPath

declDocs :: Compiled -> FilePath -> Text -> Maybe (FilePath, Text) -> IO (Maybe Text)
declDocs _ _ _ Nothing = pure Nothing
declDocs compiled docPath docSrc (Just (declPath, name)) = do
  mSrc <-
    if normalise declPath == normalise docPath
      then pure (Just docSrc)
      else do
        r <- E.try (TIO.readFile declPath)
        pure (either (\e -> let _ = (e :: IOException) in Nothing) Just r)
  pure $ do
    srcText <- mSrc
    declLine <- declStartLine
    -- The comments the module was parsed with, when it is the text read
    -- here: lexing a dependency again for each hover is most of what
    -- the hover takes.
    comments <- case Map.lookup (normalisedKey declPath) modules of
      Just lm | lmSource lm == srcText -> Just (lmComments lm)
      _ -> case lexTokensWithComments declPath srcText of
        Right (_, cs) -> Just cs
        Left _ -> Nothing
    docBlockAbove srcText comments declLine
  where
    declStartLine = do
      lm <- Map.lookup (normalisedKey declPath) modules
      let matches d = case AST.declF d of
            AST.DValue n _ _ _ -> n == name
            AST.DFunction n _ _ _ _ _ -> n == name
            _ -> False
      case [AST.declSpan d | d <- AST.moduleDecls (lmModule lm), matches d] of
        (S.Span (S.Position _ l _) _ : _) -> Just l
        _ -> Nothing

    modules = progModules (compiledProgram compiled)
    normalisedKey p =
      case [k | k <- Map.keys modules, normalise k == normalise p] of
        (k : _) -> k
        [] -> p

-- Completion ------------------------------------------------------------------

-- | A candidate before it is turned into a protocol item. 'candRank'
-- follows the name resolution ranks (spec 7.2) and drives the sort
-- order; keyword parameters of the enclosing call come first.
data Cand = Cand
  { candLabel :: Text,
    candKind :: CompletionItemKind,
    candDetail :: Maybe Text,
    candInsert :: Maybe Text,
    candRank :: Int
  }

-- | Completion candidates for a document position: names in scope
-- (locals, module top level, imports, builtins), reserved words, the
-- public members of a namespace or the fields of a record after a
-- dot, and the keyword parameters of the call being written.
completionAt :: EditorCache -> FilePath -> Text -> Position -> IO [CompletionItem]
completionAt cache path src pos0 = do
  offered <- commandCompletion cache path src pos
  map (LSP.textEdit . _Just %~ editInUtf16) <$> case offered of
    Just items -> pure items
    Nothing -> languageCompletion cache path src pos
  where
    ls = docLines src
    pos = fromUtf16 ls pos0
    editInUtf16 (LSP.InL e) = LSP.InL (e & LSP.range %~ rangeToUtf16 ls)
    editInUtf16 (LSP.InR e) = LSP.InR (e & LSP.insert %~ rangeToUtf16 ls & LSP.replace %~ rangeToUtf16 ls)

-- | 'completionAt' for a request the client made on its own, as the
-- given trigger character was typed. A space is typed everywhere, so
-- it brings only the options, subcommands and values of a command
-- string: a list of every name after each space would be in the way.
completionTriggered :: EditorCache -> Maybe Text -> FilePath -> Text -> Position -> IO [CompletionItem]
completionTriggered cache (Just " ") path src pos = fromMaybe [] <$> commandCompletion cache path src pos
completionTriggered cache _ path src pos = completionAt cache path src pos

-- | Completion inside a dispatched command string whose command word
-- has a command schema (spec appendix A): the options and subcommands that
-- may come next, or the values of the option awaiting one. 'Nothing'
-- anywhere else, which leaves the position to the language's own
-- completion.
commandCompletion :: EditorCache -> FilePath -> Text -> Position -> IO (Maybe [CompletionItem])
commandCompletion cache path src (Position pl pc) = do
  -- The word being written becomes a hole the shell parses, at which
  -- reading stops (6.6): neither a half-written word nor an option
  -- still awaiting its value keeps the rest from compiling.
  p <- compileTextPartial cache path (replaceLine (\l -> T.take tokenStart l <> "#!{\"\"}" <> T.drop col l))
  pure $ do
    core <- partialCore p
    cu <-
      listToMaybe
        [ cu
        | cu <- cpCommandUses core,
          isJust (cuEnv cu),
          S.Span (S.Position f l c) _ <- [cuSpan cu],
          normalise f == normalise path,
          l == lineIdx + 1,
          c - 1 < tokenStart
        ]
    S.Span (S.Position _ _ startCol) _ <- pure (cuSpan cu)
    schemas <- listToMaybe [m | (k, m) <- Map.toList (cpSchemas core), normalise k == normalise path]
    let written = T.drop (startCol - 1) (T.take tokenStart lineText)
        -- After the '$' and any stream specifier (6.6).
        body = T.dropWhile (`elem` ("12*" :: String)) (T.drop 1 written)
        bodyCol = startCol + (T.length written - T.length body)
        reading = readShell (commandParts (S.Position path (lineIdx + 1) bodyCol) body)
    cmd <- listToMaybe (reverse (srCommands reading))
    let name = scName cmd
        lastWord = last (name : scArgs cmd)
    -- The cursor must be in that command, past its last word.
    S.Span _ (S.Position _ endLine endCol) <- pure (swSpan lastWord)
    if endLine == lineIdx + 1 && T.all (== ' ') (T.drop (endCol - 1) (T.take tokenStart lineText)) && endCol - 1 < tokenStart
      then pure ()
      else Nothing
    if swLiteral name && swPlain name then pure () else Nothing
    schema <- Map.lookup (swPrefix name) schemas
    let (offers, editFrom) = case T.breakOn "=" token of
          (opt, eq)
            | "-" `T.isPrefixOf` opt,
              not (T.null eq) ->
                (valuesOf schema (swPrefix name) (scArgs cmd) opt, tokenStart + T.length opt + 1)
          _ -> (offersAfter schema (swPrefix name) (scArgs cmd), tokenStart)
    pure (map (offerItem editFrom) offers)
  where
    srcLines = T.splitOn "\n" src
    lineIdx = fromIntegral pl :: Int
    col = fromIntegral pc :: Int
    lineText = case drop lineIdx srcLines of
      (x : _) -> x
      [] -> ""
    before = T.take col lineText
    token = T.takeWhileEnd (/= ' ') before
    tokenStart = col - T.length token

    replaceLine f = T.intercalate "\n" (zipWith apply [0 ..] srcLines)
      where
        apply i l
          | i == (lineIdx :: Int) = f l
          | otherwise = l

    offerItem editFrom o =
      let range = Range (Position pl (fromIntegral editFrom)) (Position pl pc)
       in CompletionItem
            (ofText o)
            Nothing
            ( Just $ case ofKind o of
                OfferOption -> CompletionItemKind_Property
                OfferSubcommand -> CompletionItemKind_Keyword
                OfferValue -> CompletionItemKind_Value
            )
            Nothing
            (ofDescription o)
            Nothing
            Nothing
            Nothing
            (Just (ofText o))
            (Just (ofText o))
            Nothing
            Nothing
            Nothing
            (Just (LSP.InL (TextEdit range (ofText o))))
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing

-- | The parts of a command string read from the source, its holes
-- standing for themselves: @#{...}@ and @#!{...}@ to the closing
-- brace.
commandParts :: S.Position -> Text -> [AST.TextPart]
commandParts start = go start ""
  where
    go p acc t = case T.uncons t of
      Nothing -> chunk p acc []
      Just ('\\', rest) | "#{" `T.isPrefixOf` rest -> go p (acc <> "#{") (T.drop 2 rest)
      Just ('\\', rest) | "#!{" `T.isPrefixOf` rest -> go p (acc <> "#!{") (T.drop 3 rest)
      Just ('#', rest)
        | "{" `T.isPrefixOf` rest -> hole p acc AST.TPInterp "#{" (T.drop 1 rest)
        | "!{" `T.isPrefixOf` rest -> hole p acc AST.TPRaw "#!{" (T.drop 2 rest)
      Just (c, rest) -> go p (acc <> T.singleton c) rest

    hole p acc mk opener rest =
      let (holeText, after) = closing (1 :: Int) "" rest
          pAcc = advance p acc
          holeEnd = advance pAcc (opener <> holeText <> "}")
       in chunk p acc [mk (AST.Expr (S.Span pAcc holeEnd) (AST.EVar "_"))] <> go holeEnd "" after

    chunk _ "" more = more
    chunk p acc more = AST.TPChunk (S.Span p (advance p acc)) acc : more

    closing _ acc "" = (acc, "")
    closing d acc t = case T.uncons t of
      Just ('}', rest) | d == 1 -> (acc, rest)
      Just ('}', rest) -> closing (d - 1) (acc <> "}") rest
      Just ('{', rest) -> closing (d + 1) (acc <> "{") rest
      Just (c, rest) -> closing d (acc <> T.singleton c) rest
      Nothing -> (acc, "")

    advance p t = p {S.column = S.column p + T.length t}

-- | Completion of the language itself: what 'completionAt' offers
-- outside a command string with a schema. What is offered depends on
-- what may be written at the position ('whereAt'): a type annotation
-- offers types, @within@ the access constraints, and the braces of an
-- environment or a constraint their fields.
languageCompletion :: EditorCache -> FilePath -> Text -> Position -> IO [CompletionItem]
languageCompletion cache path src (Position pl pc)
  | afterDot = do
      p <- compileTextPartial cache path $ case context of
        InType -> healedQualified "Any"
        -- An inline constraint keeps the declaration whole.
        InWithin -> healedQualified "{}"
        _ -> healedDot
      pure (items (dotCands p))
  | InFields f seen <- context = pure (items (fieldCands f seen))
  | InType <- context = do
      p <- healed "Any"
      pure (items (typeCands p (scopeFor p)))
  | InCaseHead <- context = do
      p <- healed "Any"
      pure (items (typeCands p (scopeFor p) <> [Cand "else" CompletionItemKind_Keyword Nothing Nothing 6]))
  | InWithin <- context = do
      -- An inline constraint keeps the declaration whole.
      p <- healed "{}"
      pure (items (accessCands p (scopeFor p)))
  | otherwise = do
      p <- healed "_"
      let scope = scopeFor p
      pure . items $
        localCands p
          <> globalCands p scope
          <> tokenCands
          <> keywordCands
          <> kwParamCands p scope
  where
    -- The source is lexed once, for the position and for 'tokenCands'.
    lexed = either (const Nothing) Just (lexTokens path src)
    context = whereAt path src lexed lineIdx startCol

    -- The word being typed is replaced by a placeholder; if that still
    -- does not parse (a half-written declaration, say) the whole line
    -- is replaced by a trivial binding so that the rest of the buffer
    -- is still analysed.
    healed placeholder = do
      first <- compileTextPartial cache path (healedWord placeholder)
      if hasSyntax first
        then pure first
        else compileTextPartial cache path healedLine

    -- Narrowing is left to the client: it matches case-insensitively
    -- and fuzzily, so filtering here only ever removes candidates the
    -- user expects. It also keeps the result independent of how much
    -- of the word has been typed, which is what lets the client reuse
    -- one answer for the whole word.
    items cs =
      [ toItem c
      | c <- dedup cs,
        -- The healed buffers introduce `_` as a placeholder name.
        candLabel c /= "_"
      ]
    hasSyntax p = isJust (partialProgram p) || isJust (partialModule p)

    srcLines = T.splitOn "\n" src
    lineIdx = fromIntegral pl :: Int
    col = fromIntegral pc :: Int
    lineText = case drop lineIdx srcLines of
      (x : _) -> x
      [] -> ""
    before = T.take col lineText
    prefix = T.takeWhileEnd isIdentChar before
    startCol = col - T.length prefix

    -- Everything left of the cursor with the partial name removed; a
    -- trailing dot means a member of whatever precedes it is wanted.
    beforeName = T.dropWhileEnd isIdentChar before
    afterDot = "." `T.isSuffixOf` beforeName
    dotCol = T.length beforeName - 1
    receiver = T.dropEnd 1 beforeName
    qualifier =
      let q = T.takeWhileEnd isIdentChar receiver
       in if T.null q then Nothing else Just q
    -- A chained receiver (`a.b.`, `f().`, `xs[0].`) is not something
    -- the single name lookups below can resolve.
    chained =
      case T.unsnoc (T.dropWhileEnd isIdentChar receiver) of
        Just (_, c) -> c `elem` ['.', ')', ']']
        Nothing -> False

    replaceLine f = T.intercalate "\n" (zipWith apply [0 ..] srcLines)
      where
        apply i l
          | i == (lineIdx :: Int) = f l
          | otherwise = l

    healedWord placeholder = replaceLine (\l -> T.take startCol l <> placeholder <> T.drop col l)
    healedLine = replaceLine (const (T.replicate startCol " " <> "_ = null"))
    -- The dot and the partial member name are dropped entirely, so the
    -- receiver keeps its own type instead of becoming a bad selection.
    healedDot = replaceLine (\l -> T.take dotCol l <> T.drop col l)
    -- A namespace is no type, nor an access constraint: the qualified
    -- name as a whole is replaced.
    healedQualified placeholder = replaceLine (\l -> T.take (dotCol - maybe 0 T.length qualifier) l <> placeholder <> T.drop col l)

    cursor = S.Position path (lineIdx + 1) (startCol + 1)
    -- The last character of the receiver, for the hover lookup.
    receiverEnd = S.Position path (lineIdx + 1) dotCol

    isIdentChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_'

    scopeFor p =
      listToMaybe
        [gs | (k, gs) <- Map.toList (partialScopes p), normalise k == normalise path]

    entryPath p = maybe path progEntry (partialProgram p)

    localCands p =
      [ Cand n CompletionItemKind_Variable Nothing Nothing 1
      | m <- maybeToList (partialModule p),
        n <- localsAt path m cursor
      ]

    globalCands p (Just gs) =
      [valueCand p n t | (n, t) <- Map.toList (gsValues gs)]
        <> [ Cand n CompletionItemKind_Module Nothing Nothing 4
           | n <- Map.keys (gsNamespaces gs)
           ]
    globalCands p Nothing =
      [ Cand n CompletionItemKind_Function Nothing Nothing 2
      | m <- maybeToList (partialModule p),
        n <- topLevelNames m
      ]
        <> [builtinCand n n | n <- Map.keys builtinSchemes]

    -- A floor under everything above: names the lexer can see even
    -- when neither the loader nor the parser gets through the buffer.
    -- Ranked with the module's own top level, and only reached by
    -- 'dedup' when the analysed candidates do not already have it.
    tokenCands =
      [ Cand n CompletionItemKind_Function Nothing Nothing 2
      | n <- maybe [] tokenNamesIn lexed
      ]

    valueCand p n (VTopLevel modPath declName) =
      Cand n (kindFor ty) (renderType <$> ty) Nothing rank
      where
        ty = declType p modPath declName
        rank = if normalise modPath == normalise (entryPath p) then 2 else 3
    valueCand _ n (VBuiltin b) = builtinCand n b

    builtinCand label n = case Map.lookup n builtinSchemes of
      Just sch ->
        let ty = schemeType sch
         in Cand label (kindFor (Just ty)) (Just (renderType ty)) Nothing 5
      Nothing -> Cand label CompletionItemKind_Variable Nothing Nothing 5

    keywordCands =
      [ Cand w CompletionItemKind_Keyword Nothing Nothing 6
      | w <-
          map Tok.keywordText [minBound .. maxBound :: Tok.Keyword]
            <> ["true", "false", "null"]
            -- Keywords only where they appear (spec 3.3).
            <> ["access", "class", "instance", "on", "schema", "where", "within"]
      ]

    -- After a dot: the public members of a namespace, else the fields
    -- of the receiver's record type. Nothing at all beats guessing.
    dotCands p
      | chained = []
      | otherwise = case qualifier of
          Nothing -> []
          Just q
            | InType <- context -> [c | c <- namespaceCands p (scopeFor p) q, candKind c == CompletionItemKind_Interface]
            | InWithin <- context -> namespaceAccessCands p (scopeFor p) q
            | otherwise -> case namespaceCands p (scopeFor p) q of
                [] -> recordCands p
                cs -> cs

    namespaceCands p scope q =
      [ c
      | gs <- maybeToList scope,
        key <- maybeToList (Map.lookup q (gsNamespaces gs)),
        prog <- maybeToList (partialProgram p),
        lm <- maybeToList (Map.lookup key (progModules prog)),
        let pub = modulePublics lm,
        c <-
          [ let ty = uncurry (declType p) (namespaceMember (partialScopes p) key n)
             in Cand n (kindFor ty) (renderType <$> ty) Nothing 4
          | n <- Set.toList (pubValues pub)
          ]
            <> [ Cand n CompletionItemKind_Interface Nothing Nothing 4
               | n <- Set.toList (pubTypes pub)
               ]
      ]

    recordCands p =
      -- An optional field reads as T | Null (spec 6.8), which is what
      -- the completion should show for it.
      [ Cand n CompletionItemKind_Field (Just (renderType (readFieldType f))) Nothing 4
      | TyRecord fields <- maybeToList (receiverType p),
        (n, f) <- Map.toList fields
      ]

    -- The type elaboration recorded for the innermost expression
    -- ending at the dot.
    receiverType p = do
      core <- partialCore p
      let hits = [hi | hi <- cpHover core, covers (hiSpan hi)]
      hi <- listToMaybe (sortOn (spanSize . hiSpan) hits)
      pure (hiType hi)

    covers (S.Span (S.Position f l1 c1) (S.Position _ l2 c2)) =
      normalise f == normalise path
        && (l1, c1) <= (S.line receiverEnd, S.column receiverEnd)
        && (S.line receiverEnd, S.column receiverEnd) < (l2, c2)
    covers S.NoSpan = False

    spanSize (S.Span (S.Position _ l1 c1) (S.Position _ l2 c2)) = (l2 - l1, c2 - c1)
    spanSize S.NoSpan = (maxBound, maxBound)

    -- Keyword parameters are written `name = value` at the call site.
    -- Those the call already binds are left out.
    kwParamCands p scope =
      [ Cand n CompletionItemKind_Property Nothing (Just (n <> " = ")) 0
      | m <- maybeToList (partialModule p),
        (ns, written) <- maybeToList (enclosingCallArgs path m cursor),
        n <- calleeKeywords p scope ns,
        n `notElem` written
      ]

    calleeKeywords p scope ns = case ns of
      [n] -> case scope >>= Map.lookup n . gsValues of
        Just (VTopLevel modPath declName) -> keywordsOf p modPath declName
        -- The run options are the keyword parameters of `runnable`
        -- (spec 15.5).
        Just (VBuiltin "runnable") -> map fst dockerRunOptions
        Just (VBuiltin _) -> []
        Nothing -> keywordsOf p (entryPath p) n
      [q, n] -> case scope >>= Map.lookup q . gsNamespaces of
        Just key -> uncurry (keywordsOf p) (namespaceMember (partialScopes p) key n)
        Nothing -> []
      _ -> []

    keywordsOf p modPath declName =
      [ n
      | m <- maybeToList (moduleAt p modPath),
        ps <- maybeToList (declParams m declName),
        AST.Param _ (AST.PKeyword n _ _ _) <- ps
      ]

    moduleAt p modPath
      | normalise modPath == normalise path = partialModule p
      | otherwise = do
          prog <- partialProgram p
          lm <-
            listToMaybe
              [ l
              | (k, l) <- Map.toList (progModules prog),
                normalise k == normalise modPath
              ]
          pure (lmModule lm)

    declParams m declName =
      listToMaybe $
        [ps | AST.Decl _ (AST.DFunction n _ ps _ _ _) <- AST.moduleDecls m, n == declName]
          <> [ ps
             | AST.Decl _ (AST.DValue n _ _ (AST.Expr _ (AST.ELambda _ ps _ _))) <- AST.moduleDecls m,
               n == declName
             ]

    -- The fields of a literal whose fields are fixed, less those
    -- already written. An image option is a named argument.
    fieldCands f seen =
      [ Cand n CompletionItemKind_Field Nothing (Just (n <> sep)) 0
      | let (names, sep) = case f of
              AccessFields -> (accessFieldNames, ": ")
              RunOptionFields -> (map fst dockerRunOptions, ": ")
              ImageOptionFields -> (imageOptionNames, " = "),
        n <- names,
        n `notElem` seen
      ]

    -- The types in scope, the type parameters of the declaration being
    -- written, the namespaces a type may be qualified with, and the
    -- types the grammar knows. An access constraint is not a type.
    typeCands p scope =
      [ Cand n CompletionItemKind_TypeParameter Nothing Nothing 1
      | n <- typeParamsAt p
      ]
        <> case scope of
          Just gs ->
            [ Cand n CompletionItemKind_Interface Nothing Nothing (typeRank p tgt)
            | (n, tgt) <- Map.toList (gsTypes gs),
              not (isAccess p tgt)
            ]
              <> [ Cand n CompletionItemKind_Module Nothing Nothing 4
                 | n <- Map.keys (gsNamespaces gs)
                 ]
          Nothing ->
            [ Cand n CompletionItemKind_Interface Nothing Nothing 2
            | m <- maybeToList (partialModule p),
              AST.Decl _ (AST.DTypeAlias n _ _) <- AST.moduleDecls m
            ]
        <> [Cand n CompletionItemKind_Class Nothing Nothing 5 | n <- AST.builtinTypeNames]

    typeRank p (TAlias modPath _) = if normalise modPath == normalise (entryPath p) then 2 else 3
    typeRank _ (TBuiltinAlias _) = 5

    isAccess p (TAlias modPath n) =
      not $
        null
          [ ()
          | m <- maybeToList (moduleAt p modPath),
            AST.Decl _ (AST.DAccess n' _) <- AST.moduleDecls m,
            n' == n
          ]
    isAccess _ (TBuiltinAlias _) = False

    accessCands p scope = case scope of
      Just gs ->
        [ Cand n CompletionItemKind_Constant Nothing Nothing (typeRank p tgt)
        | (n, tgt) <- Map.toList (gsTypes gs),
          isAccess p tgt
        ]
          -- A namespace an access constraint may be qualified with.
          <> [ Cand n CompletionItemKind_Module Nothing Nothing 4
             | (n, key) <- Map.toList (gsNamespaces gs),
               not (null (accessMembers p key))
             ]
      Nothing ->
        [ Cand n CompletionItemKind_Constant Nothing Nothing 2
        | m <- maybeToList (partialModule p),
          AST.Decl _ (AST.DAccess n _) <- AST.moduleDecls m
        ]

    -- The access constraints a namespace makes public.
    namespaceAccessCands p scope q =
      [ Cand n CompletionItemKind_Constant Nothing Nothing 4
      | gs <- maybeToList scope,
        key <- maybeToList (Map.lookup q (gsNamespaces gs)),
        n <- accessMembers p key
      ]

    accessMembers p key =
      [ n
      | prog <- maybeToList (partialProgram p),
        lm <- maybeToList (Map.lookup key (progModules prog)),
        n <- Set.toList (pubTypes (modulePublics lm)),
        tgt <- maybeToList (Map.lookup key (partialScopes p) >>= Map.lookup n . gsTypes),
        isAccess p tgt
      ]

    -- The type parameters of the declaration the cursor is in.
    typeParamsAt p =
      [ n
      | m <- maybeToList (partialModule p),
        AST.Decl sp f <- AST.moduleDecls m,
        holds sp,
        tps <- case f of
          AST.DFunction _ tps _ _ _ _ -> [tps]
          AST.DTypeAlias _ tps _ -> [tps]
          _ -> [],
        AST.TypeParam (Tok.Spanned _ n) _ <- tps
      ]

    holds (S.Span (S.Position f l1 c1) (S.Position _ l2 c2)) =
      normalise f == normalise path
        && (l1, c1) <= (S.line cursor, S.column cursor)
        && (S.line cursor, S.column cursor) <= (l2, c2)
    holds S.NoSpan = False

    topLevelNames m =
      [ n
      | AST.Decl _ f <- AST.moduleDecls m,
        n <- case f of
          AST.DValue n' _ _ _ -> [n']
          AST.DFunction n' _ _ _ _ _ -> [n']
          _ -> []
      ]

    declType p modPath declName = do
      core <- partialCore p
      cd <- Map.lookup (modPath, declName) (cpDecls core)
      pure (cdType cd)

    kindFor (Just (TyFun _ _)) = CompletionItemKind_Function
    kindFor _ = CompletionItemKind_Variable

    -- The same name can be reached at several ranks; keep the nearest.
    dedup cs =
      Map.elems $
        Map.fromListWith
          (\new old -> if candRank new < candRank old then new else old)
          [(candLabel c, c) | c <- cs]

    toItem c =
      CompletionItem
        (candLabel c)
        Nothing
        (Just (candKind c))
        Nothing
        (candDetail c)
        Nothing
        Nothing
        Nothing
        (Just (T.pack (show (candRank c)) <> "-" <> candLabel c))
        Nothing
        (candInsert c)
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing

-- | Top level and imported names read straight off the token stream.
--
-- The lexer accepts a great deal that the parser rejects, so this
-- keeps the names a user has already written available while the
-- buffer as a whole is still half-written: a declaration is any
-- identifier that is followed by @(@, @=@ or @:@ and either sits in
-- column one or directly follows an @export@\/@internal@ marker.
tokenNamesIn :: [Tok.Spanned Tok.Token] -> [Text]
tokenNamesIn ts = declNames ts <> importNames ts
  where
    declNames toks =
      [ n
      | (prev, Tok.Spanned sp t, next) <- zip3 (Nothing : map Just toks) toks (drop 1 toks),
        inColumnOne sp || maybe False isMarker prev,
        n <- identText t,
        opensDecl (Tok.spannedValue next)
      ]

    -- `export name = ...` / `internal name = ...` (spec 5): the name
    -- sits one token right of the declaration start.
    isMarker (Tok.Spanned _ (Tok.TKw k)) = k `elem` [Tok.KExport, Tok.KInternal]
    isMarker _ = False

    opensDecl Tok.TLParen = True
    opensDecl Tok.TAssign = True
    opensDecl Tok.TColon = True
    opensDecl _ = False

    inColumnOne (S.Span (S.Position _ _ c) _) = c == 1
    inColumnOne S.NoSpan = False

    identText (Tok.TLowerId n) = [n]
    identText (Tok.TUpperId n) = [n]
    identText _ = []

    importNames (Tok.Spanned _ (Tok.TKw Tok.KImport) : rest) =
      boundByImport rest <> importNames rest
    -- `export { a, b as c } from "..."` binds its names here too.
    importNames (Tok.Spanned _ (Tok.TKw Tok.KExport) : rest) =
      boundByImport rest <> importNames rest
    importNames (_ : rest) = importNames rest
    importNames [] = []

    -- `import * as m from "..."`
    boundByImport
      ( Tok.Spanned _ (Tok.TOp Tok.OpMul)
          : Tok.Spanned _ (Tok.TKw Tok.KAs)
          : Tok.Spanned _ alias
          : _
        ) = identText alias
    -- `import { a, b as c } from "..."`
    boundByImport (Tok.Spanned _ Tok.TLBrace : rest) = specNames rest
    boundByImport _ = []

    specNames
      ( Tok.Spanned _ _
          : Tok.Spanned _ (Tok.TKw Tok.KAs)
          : Tok.Spanned _ alias
          : rest
        ) = identText alias <> nextSpec rest
    specNames (Tok.Spanned _ t : rest) = identText t <> nextSpec rest
    specNames [] = []

    nextSpec (Tok.Spanned _ Tok.TComma : rest) = specNames rest
    nextSpec _ = []
