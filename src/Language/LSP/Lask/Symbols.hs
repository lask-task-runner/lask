{-# LANGUAGE OverloadedStrings #-}

-- | Document symbols: the outline of a module's top-level
-- declarations, a class and an instance with their methods.
module Language.LSP.Lask.Symbols
  ( Outline (..),
    Kind (..),
    outlineOf,
  )
where

import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask (EditorCache, Partial (..), compileTextPartial)
import Language.Lask.Elaborate (CoreDecl (..), CoreProgram (..))
import Language.Lask.Lexer (lexTokens)
import qualified Language.Lask.Lexer.Token as Tok
import qualified Language.Lask.Span as S
import qualified Language.Lask.Syntax.AST as AST
import Language.Lask.Types (renderType)
import System.FilePath (normalise)

data Kind
  = KValue
  | KFunction
  | KType
  | KAccess
  | KClass
  | KInstance
  | KMethod
  | KCommand
  | KNamespace
  deriving (Show, Eq)

-- | An entry of the outline: its name, what it is, its type or
-- other detail, the span of the whole declaration and of its name,
-- and its members.
data Outline = Outline
  { olName :: Text,
    olKind :: Kind,
    olDetail :: Maybe Text,
    olSpan :: S.Span,
    olNameSpan :: S.Span,
    olChildren :: [Outline]
  }
  deriving (Show, Eq)

-- | The outline of a document. A document that does not parse has
-- none.
outlineOf :: EditorCache -> FilePath -> Text -> IO [Outline]
outlineOf cache path src = do
  p <- compileTextPartial cache path src
  pure $ case partialModule p of
    Nothing -> []
    Just m -> mapMaybe (entry (partialCore p)) (AST.moduleDecls m)
  where
    toks = either (const []) id (lexTokens path src)

    nameIn sp name =
      case [tsp | Tok.Spanned tsp t <- toks, named name t, inside tsp sp] of
        (n : _) -> n
        [] -> sp
    named name (Tok.TLowerId n) = n == name
    named name (Tok.TUpperId n) = n == name
    named _ _ = False
    inside (S.Span a b) (S.Span s e) = s <= a && b <= e
    inside _ _ = False

    typeOf core name = do
      c <- core
      cd <- Map.lookup (path, name) (cpDecls c) `orElse` lookupNormalised c name
      Just (renderType (cdType cd))
    orElse (Just x) _ = Just x
    orElse Nothing y = y
    lookupNormalised c name =
      case [cd | ((k, n), cd) <- Map.toList (cpDecls c), n == name, normalise k == normalise path] of
        (cd : _) -> Just cd
        [] -> Nothing

    leaf name kind detail sp = Outline name kind detail sp (nameIn sp name) []

    entry core (AST.Decl sp f) = case f of
      AST.DFunction n _ _ _ _ _ -> Just (leaf n KFunction (typeOf core n) sp)
      AST.DValue n _ _ (AST.Expr _ (AST.ELambda {})) -> Just (leaf n KFunction (typeOf core n) sp)
      AST.DValue n _ _ _ -> Just (leaf n KValue (typeOf core n) sp)
      AST.DTypeAlias n _ t -> Just (leaf n KType (Just (AST.renderSType t)) sp)
      AST.DAccess n _ -> Just (leaf n KAccess Nothing sp)
      AST.DClass n _ ms ->
        Just
          (leaf n KClass Nothing sp)
            { olChildren =
                [ Outline m KMethod (typeOf core m) (AST.cmSpan cm) msp []
                | cm <- ms,
                  let Tok.Spanned msp m = AST.cmName cm
                ]
            }
      AST.DInstance _ q (Tok.Spanned csp c) t ms ->
        let name = maybe "" ((<> ".") . Tok.spannedValue) q <> c <> "<" <> AST.renderSType t <> ">"
         in Just
              Outline
                { olName = name,
                  olKind = KInstance,
                  olDetail = Nothing,
                  olSpan = sp,
                  olNameSpan = csp,
                  olChildren =
                    [ (leaf n KMethod Nothing msp)
                    | AST.Decl msp (AST.DFunction n _ _ _ _ _) <- ms
                    ]
                }
      AST.DCommand ns _ _ ->
        Just
          Outline
            { olName = "command { " <> T.intercalate ", " (map (quote . Tok.spannedValue) ns) <> " }",
              olKind = KCommand,
              olDetail = Nothing,
              olSpan = sp,
              olNameSpan = case ns of
                (Tok.Spanned nsp _ : _) -> nsp
                [] -> sp,
              olChildren = []
            }
      AST.DImportNamespace a i -> Just (leaf a KNamespace (Just (quote i)) sp)
      AST.DExportNamespace a i -> Just (leaf a KNamespace (Just (quote i)) sp)
      _ -> Nothing

    quote t = "\"" <> t <> "\""
