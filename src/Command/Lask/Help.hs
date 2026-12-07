{-# LANGUAGE OverloadedStrings #-}

-- | Function help (spec 11.6): the model behind @lask run \<fn\>
-- --help@ and its text and JSON renderings.
--
-- The information comes from three places, as spec 11.6 prescribes:
-- names, parameter kinds, secrecy and default values from the surface
-- syntax; types from static verification; prose from the
-- documentation comment (spec 3.1). Nothing here evaluates the
-- module — default values are shown as the source text that produced
-- them.
module Command.Lask.Help
  ( FunctionHelp (..),
    ParamHelp (..),
    ParamKind (..),
    buildFunctionHelp,
    renderHelpText,
    renderHelpJson,
    renderListText,
    renderListJson,

    -- * Declaration shape, shared with shell completion (spec 11.7)
    declParams,
    isFunctionDecl,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import Command.Lask.ArgCodec (isFlagType)
import Command.Lask.Envs (EnvRef (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Doc (DocComment (..))
import Language.Lask.Core.AST (Core (..), CoreF (..), Lam (..), ParamCheck (..), renderAliasedType, renderRefinedType)
import Language.Lask.Elaborate (CoreDecl (..), StaticParams (..), declContract)
import Language.Lask.Span (Position (..), Span (..), spanText)
import qualified Language.Lask.Syntax.AST as AST
import Language.Lask.Types (Type (..), renderBound, varDisplay)
import Language.Lask.Utils (cliPath, snakeToKebab)

data ParamKind = ParamPositional | ParamVariadic | ParamKeyword
  deriving (Show, Eq)

data ParamHelp = ParamHelp
  { phName :: Text,
    phKind :: ParamKind,
    -- | 'Nothing' when the module did not type check far enough to
    -- determine it; rendered as @?@.
    phType :: Maybe Text,
    -- | The type as the usage line shows it: a refined type (spec 4.7)
    -- without its predicates.
    phUsageType :: Maybe Text,
    phDefault :: Maybe Text,
    -- | A keyword parameter without a default, which a call has to
    -- give (spec 7.5).
    phRequired :: Bool,
    -- | A keyword parameter written alone on the command line to bind
    -- @true@ (spec 11.2).
    phFlag :: Bool,
    phSecret :: Bool,
    phDoc :: Maybe Text
  }
  deriving (Show, Eq)

data FunctionHelp = FunctionHelp
  { fhName :: Text,
    -- | Type parameters the declaration binds (spec 4.2). Shown where
    -- the declaration is described, never where the name is something
    -- to type (11.6).
    fhTypeParams :: [Text],
    fhModule :: FilePath,
    fhLine :: Maybe Int,
    fhSummary :: Maybe Text,
    fhDescription :: Maybe Text,
    fhParams :: [ParamHelp],
    fhReturn :: Maybe Text,
    fhReturnDoc :: Maybe Text,
    fhEnvs :: [EnvRef],
    fhExamples :: [Text],
    fhHidden :: Bool,
    -- | Whether the declaration is a function. Plain value bindings
    -- are callable with no arguments (spec 11.2) and have help of
    -- their own, but they are not tasks and are left out of listings.
    fhFunction :: Bool,
    -- | Whether the project file asks for confirmation before this
    -- function runs, described (spec 5, 11.6).
    fhConfirm :: Maybe Text
  }
  deriving (Show, Eq)

-- Building --------------------------------------------------------------------

-- | Assemble the help of one declaration. @src@ is the text of the
-- module the declaration was written in, used to show default values
-- verbatim.
buildFunctionHelp ::
  FilePath ->
  Text ->
  AST.Decl ->
  Maybe CoreDecl ->
  DocComment ->
  [EnvRef] ->
  FunctionHelp
buildFunctionHelp path src decl mCore doc envs =
  FunctionHelp
    { fhName = declName decl,
      fhTypeParams = declTypeParams decl <> inferredTypeParams,
      fhModule = path,
      fhLine = declLine decl,
      fhSummary = docSummary doc,
      fhDescription = docDescription doc,
      fhParams = map paramHelp (declParams decl),
      fhReturn = returnType,
      fhReturnDoc = docReturn doc,
      fhEnvs = envs,
      fhExamples = docExamples doc,
      fhHidden = docHidden doc,
      fhFunction = isFunctionDecl decl || isFunctionType,
      fhConfirm = Nothing
    }
  where
    params = cdParams =<< mCore

    -- Those its unannotated parameters' types gave it (spec 4.3),
    -- after the ones it writes.
    inferredTypeParams = case mCore of
      Just cd ->
        [ varDisplay v <> maybe "" ((": " <>) . renderBound) (Map.lookup v (cdBounds cd))
        | v <- cdTypeVars cd,
          "%" `T.isSuffixOf` v
        ]
      Nothing -> []

    isFunctionType = case cdType <$> mCore of
      Just (TyFun _ _) -> True
      _ -> False

    -- A refined type is shown with its predicates as written (spec
    -- 4.7).
    lamOf = case coreF . cdCore <$> mCore of
      Just (CLam lam) -> Just lam
      _ -> Nothing
    paramContract n = lamOf >>= \lam -> lookup n [(pcName pc, pcContract pc) | pc <- lamChecks lam]
    resultContract = case coreF . lamBody <$> lamOf of
      Just (CCheck _ k _) -> Just k
      _ -> Nothing

    returnType = case cdType <$> mCore of
      Just (TyFun _ r) -> Just (renderRefinedType r resultContract)
      -- A plain value binding is callable with no arguments
      -- (spec 11.2), so its own type is what the call returns.
      Just t | null (declParams decl) -> Just (renderRefinedType t (declContract =<< mCore))
      Just _ -> Nothing
      -- A declaration that did not elaborate still shows the type it
      -- was annotated with (spec 11.6: only a type that cannot be
      -- determined is shown as `?`).
      Nothing -> case AST.declF decl of
        AST.DFunction _ _ _ ann _ _ -> AST.renderSType <$> ann
        AST.DValue _ _ ann _ | null (declParams decl) -> AST.renderSType <$> ann
        _ -> Nothing

    paramHelp p = case AST.paramF p of
      AST.PPositional n sec ann ->
        ParamHelp n ParamPositional (typeOf spPositional n ann) (plainTypeOf spPositional n ann) Nothing False False (isSecret sec) (docOf n)
      AST.PVariadic n ann ->
        ParamHelp n ParamVariadic (variadicType n ann) (variadicType n ann) Nothing False False False (docOf n)
      AST.PKeyword n sec ann dflt ->
        ParamHelp
          n
          ParamKeyword
          (typeOf spKeywords n ann)
          (plainTypeOf spKeywords n ann)
          (defaultOf sec =<< dflt)
          (null dflt)
          (isFlag n ann)
          (isSecret sec)
          (docOf n)

    -- From the elaborated type, or the annotation as written.
    isFlag n ann = case params of
      Just sp -> maybe False isFlagType (lookup n (spKeywords sp))
      Nothing -> (AST.renderSType <$> ann) `elem` [Just "Bool", Just "Bool | Null"]

    -- The elaborated type, or the annotation as written when the
    -- declaration did not elaborate.
    typeOf field n ann = case params of
      Just sp -> (`renderRefinedType` paramContract n) <$> lookup n (field sp)
      Nothing -> AST.renderSType <$> ann

    plainTypeOf field n ann = case params of
      Just sp -> (`renderAliasedType` paramContract n) <$> lookup n (field sp)
      Nothing -> AST.renderSType . unrefined <$> ann

    unrefined t = case AST.stypeF t of
      AST.SRefined _ b _ -> b
      _ -> t

    variadicType n ann = case params of
      Just sp -> do
        (_, elemTy) <- spVariadic sp
        pure (renderRefinedType (TyArray elemTy) (paramContract n))
      Nothing -> AST.renderSType <$> ann

    -- Shown as written, never evaluated (spec 11.6); a secret binding
    -- never reveals its value (spec 12.8).
    defaultOf sec dflt
      | isSecret sec = Just "<secret>"
      | otherwise = case T.strip (spanText src (AST.exprSpan dflt)) of
          "" -> Nothing
          t -> Just t

    isSecret AST.Secret = True
    isSecret AST.Public = False

    docOf n = lookup n (docParams doc)

-- | The type parameters a declaration binds (spec 4.2), each with its
-- bound as written: @T@, @T: orderable@.
declTypeParams :: AST.Decl -> [Text]
declTypeParams d = case AST.declF d of
  AST.DFunction _ tps _ _ _ _ -> rendered tps
  AST.DValue _ _ _ (AST.Expr _ (AST.ELambda tps _ _ _)) -> rendered tps
  _ -> []
  where
    rendered tps = [T.drop 1 (T.dropEnd 1 (AST.renderTypeParams [tp])) | tp <- tps]

-- | The declaration's name with its type parameters, for the places
-- that describe it rather than ask for it to be typed (spec 11.6).
-- | The name as the text form shows it: in the kebab-case the command
-- line is written in (spec 11.2, 11.6), with any type parameters.
declaredAs :: FunctionHelp -> Text
declaredAs fh
  | null (fhTypeParams fh) = cliPath (fhName fh)
  | otherwise = cliPath (fhName fh) <> "<" <> T.intercalate ", " (fhTypeParams fh) <> ">"

declName :: AST.Decl -> Text
declName d = case AST.declF d of
  AST.DValue n _ _ _ -> n
  AST.DFunction n _ _ _ _ _ -> n
  _ -> ""

declLine :: AST.Decl -> Maybe Int
declLine d = case AST.declSpan d of
  Span (Position _ l _) _ -> Just l
  NoSpan -> Nothing

-- | A declaration written as a function, or bound directly to a
-- lambda.
isFunctionDecl :: AST.Decl -> Bool
isFunctionDecl d = case AST.declF d of
  AST.DFunction {} -> True
  AST.DValue _ _ _ (AST.Expr _ AST.ELambda {}) -> True
  _ -> False

-- | The parameters a declaration exposes to the CLI: those of a
-- function declaration, or of a directly lambda-valued binding.
declParams :: AST.Decl -> [AST.Param]
declParams d = case AST.declF d of
  AST.DFunction _ _ ps _ _ _ -> ps
  AST.DValue _ _ _ (AST.Expr _ (AST.ELambda _ ps _ _)) -> ps
  _ -> []

-- Text rendering ---------------------------------------------------------------

-- | The text form of spec 11.6. Sections with no content are omitted.
renderHelpText :: Text -> FunctionHelp -> Text
renderHelpText subcommand fh =
  T.intercalate "\n\n" (filter (not . T.null) sections) <> "\n"
  where
    sections =
      [ title,
        section "Usage:" [usageLine],
        fromMaybe "" (fhDescription fh),
        paramsSection,
        returnsSection,
        confirmSection,
        envsSection,
        examplesSection,
        definedAt
      ]

    title = case fhSummary fh of
      Just s -> declaredAs fh <> " - " <> s
      Nothing -> declaredAs fh

    usageLine =
      T.unwords $
        ["lask", subcommand, cliPath (fhName fh)] <> map usageParam (fhParams fh)

    usageParam p = case phKind p of
      ParamPositional -> "<" <> cliName p <> ">"
      ParamVariadic -> "[<" <> cliName p <> "> ...]"
      ParamKeyword
        | phRequired p -> keywordUsage p
        | otherwise -> "[" <> keywordUsage p <> "]"

    keywordUsage p
      | phFlag p = "--" <> cliName p
      | otherwise = "--" <> cliName p <> " <" <> fromMaybe "?" (phUsageType p) <> ">"

    cliName = snakeToKebab . phName

    typeText p = fromMaybe "?" (phType p)

    paramsSection
      | null (fhParams fh) = ""
      | otherwise = section "Parameters:" (concatMap paramLines (fhParams fh))

    paramLines p = paramSignature p : maybe [] (map indentDoc . T.lines) (phDoc p)

    paramSignature p =
      prefix <> cliName p <> " : " <> typeText p <> maybe "" (" = " <>) (phDefault p) <> required
      where
        required = if phRequired p then "  (required)" else ""
        prefix = case phKind p of
          ParamPositional -> ""
          ParamVariadic -> "..."
          ParamKeyword -> "--"

    returnsSection = case fhReturn fh of
      Nothing -> ""
      Just t -> section "Returns:" (t : maybe [] (map indentDoc . T.lines) (fhReturnDoc fh))

    confirmSection = case fhConfirm fh of
      Nothing -> ""
      Just c -> section "Confirmation:" [c <> " (lask.json); pass --confirm to approve without a terminal"]

    -- A task that runs only in the default environment says nothing
    -- worth a section (spec 11.6).
    envsSection
      | all ((== "local") . refKind) (fhEnvs fh) = ""
      | otherwise = section "Environments:" (columns (map envRow (fhEnvs fh)))

    examplesSection
      | null (fhExamples fh) = ""
      | otherwise = section "Examples:" (concatMap T.lines (fhExamples fh))

    definedAt = case fhLine fh of
      Just l -> "Defined at " <> T.pack (fhModule fh) <> ":" <> T.pack (show l)
      Nothing -> ""

    indentDoc = ("    " <>)

section :: Text -> [Text] -> Text
section header body = T.intercalate "\n" (header : map ("  " <>) body)

-- | Drop the fields that would only repeat one another: a bare
-- @#local@ is just @local@, and an image head is labelled by its own
-- image.
-- | One environment as @envs list@ writes it (spec 11.4, 11.6): its
-- head and its kind.
envRow :: EnvRef -> [Text]
envRow ref = [refHead ref, refKind ref]

-- | Left-align rows into columns padded to the widest cell.
columns :: [[Text]] -> [Text]
columns rows = map (T.stripEnd . T.concat . zipWith pad [0 ..]) rows
  where
    width :: Int -> Int
    width i = maximum (0 : [T.length cell | r <- rows, (j, cell) <- zip [0 ..] r, j == i])
    pad :: Int -> Text -> Text
    pad i cell = cell <> T.replicate (width i - T.length cell + 2) " "

-- | The function list of @lask run --help@.
renderListText :: FilePath -> [FunctionHelp] -> Text
renderListText path fhs
  | null visible = ""
  | otherwise =
      T.intercalate "\n" $
        ("Functions in " <> T.pack path <> ":")
          : map ("  " <>) (columns [[declaredAs f, fromMaybe "" (fhSummary f)] | f <- visible])
  where
    visible = filter listed fhs

-- JSON rendering ----------------------------------------------------------------

renderHelpJson :: FunctionHelp -> A.Value
renderHelpJson fh =
  A.object
    [ ("kind", A.String "function-help"),
      ("module", A.String (T.pack (fhModule fh))),
      ("function", A.String (fhName fh)),
      ("location", maybe A.Null locationJson (fhLine fh)),
      ("summary", maybeText (fhSummary fh)),
      ("description", maybeText (fhDescription fh)),
      ("params", A.toJSON (map paramJson (fhParams fh))),
      ("returns", returnsJson),
      ("environments", A.toJSON (map envJson (fhEnvs fh))),
      ("examples", A.toJSON (fhExamples fh)),
      ("confirm", maybeText (fhConfirm fh))
    ]
  where
    locationJson l = A.object [("line", A.Number (fromIntegral l)), ("column", A.Number 1)]

    returnsJson = case fhReturn fh of
      Nothing -> A.Null
      Just t -> A.object [("type", A.String t), ("doc", maybeText (fhReturnDoc fh))]

    paramJson p =
      A.object
        [ ("name", A.String (phName p)),
          ("kind", A.String (kindText (phKind p))),
          ("type", maybeText (phType p)),
          ("default", maybeText (phDefault p)),
          ("required", A.Bool (phRequired p)),
          ("secret", A.Bool (phSecret p)),
          ("doc", maybeText (phDoc p))
        ]

    kindText k = case k of
      ParamPositional -> "positional"
      ParamVariadic -> "variadic"
      ParamKeyword -> "keyword"

renderListJson :: FilePath -> [FunctionHelp] -> A.Value
renderListJson path fhs =
  A.object
    [ ("kind", A.String "function-list"),
      ("module", A.String (T.pack path)),
      ("functions", A.toJSON (map entry (filter listed fhs)))
    ]
  where
    entry fh =
      A.object
        [ ("name", A.String (fhName fh)),
          ("summary", maybeText (fhSummary fh)),
          ("signature", A.String (signature fh))
        ]

-- | A declaration-shaped one-liner: @build(target: String, --out: String = "dist"): String@.
signature :: FunctionHelp -> Text
signature fh =
  fhName fh
    <> "("
    <> T.intercalate ", " (map param (fhParams fh))
    <> ")"
    <> maybe "" (": " <>) (fhReturn fh)
  where
    param p =
      prefix p <> phName p <> ": " <> fromMaybe "?" (phType p) <> maybe "" (" = " <>) (phDefault p)
    prefix p = case phKind p of
      ParamPositional -> ""
      ParamVariadic -> "..."
      ParamKeyword -> "--"

-- | Listings show the module's tasks: its functions, minus the ones
-- marked @\@hidden@ (spec 11.6).
listed :: FunctionHelp -> Bool
listed fh = fhFunction fh && not (fhHidden fh)

envJson :: EnvRef -> A.Value
envJson ref =
  A.object
    [ (AK.fromText "environment", A.String (refHead ref)),
      (AK.fromText "kind", A.String (refKind ref))
    ]

maybeText :: Maybe Text -> A.Value
maybeText = maybe A.Null A.String
