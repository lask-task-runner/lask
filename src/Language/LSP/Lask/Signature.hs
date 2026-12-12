{-# LANGUAGE OverloadedStrings #-}

-- | Signature help: the parameters of the function whose argument list
-- the cursor is in, and the one the argument being written binds.
--
-- The call is found in the tokens before the cursor, since its
-- argument list is usually unclosed while it is being written; the
-- callee is resolved as go to definition resolves it, from the buffer
-- or, when that does not load, from the buffer with the call closed.
module Language.LSP.Lask.Signature
  ( Signature (..),
    signatureAt,
  )
where

import Data.Maybe (listToMaybe)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Builtins.Doc (builtinDocs, renderBuiltinDoc)
import Language.Lask.Builtins.Sig (builtinSchemes, schemeType)
import Language.Lask.Doc (docBlockAbove)
import Language.Lask.Elaborate (CoreDecl (..), CoreProgram (..))
import Language.Lask (EditorCache)
import Language.Lask.Lexer (lexTokens, lexTokensWithComments)
import qualified Language.Lask.Lexer.Token as Tok
import Language.Lask.Module.Loader (LoadedModule (..), Program (..))
import qualified Language.Lask.Span as S
import qualified Language.Lask.Syntax.AST as AST
import Language.Lask.Types (Type (..), renderType)
import Language.LSP.Lask.Navigation (Symbol (..), symbolAt)
import System.FilePath (normalise)

-- | A signature: its label, the span of each parameter in the label
-- (offsets in UTF-16 code units, as the protocol counts them), its
-- documentation, and the parameter the argument being written binds.
data Signature = Signature
  { sigLabel :: Text,
    sigParams :: [(Int, Int)],
    sigDoc :: Maybe Text,
    sigActive :: Maybe Int
  }
  deriving (Show, Eq)

-- | An argument of the call already written: a positional one, or a
-- keyword one with its name.
data Written = Positional | Keyword Text
  deriving (Show, Eq)

-- | The signature at a 0-based line and column of a document, the
-- column counted in characters.
signatureAt :: EditorCache -> FilePath -> Text -> Int -> Int -> IO (Maybe Signature)
signatureAt cache path src line col = case lexTokens path prefix of
  Left _ -> pure Nothing
  Right toks -> case openCall (reverse toks) of
    Nothing -> pure Nothing
    Just (calleeToks, Tok.Spanned parenSp _, args, current) -> case calleeToks of
      Tok.Spanned csp (Tok.TLowerId name) : _
        | adjacent csp parenSp,
          S.Span (S.Position _ cl cc) _ <- csp -> do
            resolved <- symbolAt cache path src cl cc
            resolved' <- case resolved of
              Just r -> pure (Just r)
              Nothing -> symbolAt cache path (healed parenSp) cl cc
            let qualified = case drop 1 calleeToks of
                  Tok.Spanned _ Tok.TDot : _ -> True
                  _ -> False
            pure $ case resolved' of
              Just (Top k n, prog, core) -> declared prog core k n >>= Just . active args current
              Nothing | not qualified -> active args current <$> builtin name
              _ -> Nothing
      _ -> pure Nothing
  where
    ls = T.splitOn "\n" src
    prefix = T.intercalate "\n" (take line ls <> [T.take col (mconcat (take 1 (drop line ls)))])

    adjacent (S.Span _ e) (S.Span s _) = e == s
    adjacent _ _ = False

    -- The buffer with the call closed right after its parenthesis and
    -- the rest of the line dropped, for when the call is half-written.
    healed (S.Span (S.Position _ pl pc) _) =
      T.intercalate "\n" $
        take (pl - 1) ls
          <> [T.take pc (mconcat (take 1 (drop (pl - 1) ls))) <> ")"]
          <> drop (line + 1) ls
    healed S.NoSpan = src

-- | The innermost parenthesis the cursor is in that no bracket closes:
-- the tokens before it (nearest first), the parenthesis, the
-- arguments written before the one at the cursor, and that one.
openCall ::
  [Tok.Spanned Tok.Token] ->
  Maybe ([Tok.Spanned Tok.Token], Tok.Spanned Tok.Token, [Written], Written)
openCall = go (0 :: Int) [] []
  where
    -- Read backwards: `segment` is the argument being read, in source
    -- order, and `done` the arguments after it, also in source order,
    -- so that at the parenthesis `segment : done` is every argument,
    -- the one at the cursor last.
    go _ _ _ [] = Nothing
    go depth segment done (tk@(Tok.Spanned _ t) : rest)
      | t `elem` [Tok.TRParen, Tok.TRBracket, Tok.TRBrace] = go (depth + 1) (tk : segment) done rest
      | t == Tok.TLParen,
        depth == 0,
        Just (cur, before) <- unsnoc (map written (segment : done)) =
          Just (rest, tk, before, cur)
      | t `elem` [Tok.TLBracket, Tok.TLBrace], depth == 0 = Nothing
      | t `elem` [Tok.TLParen, Tok.TLBracket, Tok.TLBrace] = go (depth - 1) (tk : segment) done rest
      | t == Tok.TComma, depth == 0 = go depth [] (segment : done) rest
      | otherwise = go depth (tk : segment) done rest

    unsnoc xs = case reverse xs of
      (x : rest) -> Just (x, reverse rest)
      [] -> Nothing

    written seg = case map Tok.spannedValue (filter (not . isNewline) seg) of
      (Tok.TLowerId n : Tok.TAssign : _) -> Keyword n
      _ -> Positional
    isNewline (Tok.Spanned _ t) = t == Tok.TNewline

-- | The signature with the parameter the argument at the cursor binds:
-- a keyword argument its keyword parameter, a positional one the
-- positional parameter at its place, the variadic one past the rest,
-- or else the first keyword parameter not yet bound.
active :: [Written] -> Written -> (Signature, [AST.ParamF]) -> Signature
active before current (sig, params) = sig {sigActive = idx}
  where
    idx = case current of
      Keyword n -> listToMaybe [i | (i, AST.PKeyword n' _ _ _) <- indexed, n' == n]
      Positional ->
        let k = length (filter (== Positional) before)
            positional = [i | (i, p) <- indexed, isPositional p]
         in case drop k positional of
              (i : _) -> Just i
              -- Past the positional parameters, the first keyword one
              -- not yet bound, which is what is likely written next.
              [] ->
                listToMaybe $
                  [i | (i, AST.PVariadic {}) <- indexed]
                    <> [i | (i, AST.PKeyword n _ _ _) <- indexed, Keyword n `notElem` before]
    indexed = zip [0 ..] params
    isPositional AST.PPositional {} = True
    isPositional AST.PVariadic {} = True
    isPositional _ = False

-- | The signature of a declaration of the program, with its
-- parameters as written.
declared :: Program -> Maybe CoreProgram -> FilePath -> Text -> Maybe (Signature, [AST.ParamF])
declared prog core k name = do
  lm <- listToMaybe [m | (p, m) <- Map.toList (progModules prog), normalise p == normalise k]
  let src = lmSource lm
      decls = AST.moduleDecls (lmModule lm)
      slice sp = T.unwords (T.words (spanText src sp))
      result written = case written of
        Just t -> Just (AST.renderSType t)
        Nothing -> do
          c <- core
          cd <- listToMaybe [cd | (_, cd) <- Map.toList (cpDecls c), cdName cd == name, normalise (cdModule cd) == normalise k]
          case cdType cd of
            TyFun _ r -> Just (renderType r)
            _ -> Nothing
  (declLine, ps, ret) <-
    listToMaybe $
      [ (lineOf sp, ps, result rt)
      | AST.Decl sp (AST.DFunction n _ ps rt _ _) <- decls,
        n == name
      ]
        <> [ (lineOf sp, ps, result rt)
           | AST.Decl sp (AST.DValue n _ _ (AST.Expr _ (AST.ELambda _ ps rt _))) <- decls,
             n == name
           ]
        <> [ (lineOf (AST.cmSpan cm), AST.cmParams cm, Just (AST.renderSType (AST.cmReturn cm)))
           | AST.Decl _ (AST.DClass _ _ ms) <- decls,
             cm <- ms,
             Tok.spannedValue (AST.cmName cm) == name
           ]
  let doc = do
        l <- declLine
        comments <- either (const Nothing) (Just . snd) (lexTokensWithComments (lmPath lm) src)
        docBlockAbove src comments l
  pure (signature name [slice (AST.paramSpan p) | p <- ps] ret doc, map AST.paramF ps)
  where
    lineOf (S.Span (S.Position _ l _) _) = Just l
    lineOf S.NoSpan = Nothing

-- | The signature of a builtin: its parameters are its argument types.
builtin :: Text -> Maybe (Signature, [AST.ParamF])
builtin name = do
  sch <- Map.lookup name builtinSchemes
  case schemeType sch of
    TyFun args r ->
      Just
        ( signature name (map renderType args) (Just (renderType r)) (renderBuiltinDoc <$> Map.lookup name builtinDocs),
          [AST.PPositional "_" AST.Public Nothing | _ <- args]
        )
    _ -> Nothing

signature :: Text -> [Text] -> Maybe Text -> Maybe Text -> Signature
signature name params ret doc =
  Signature
    { sigLabel = name <> "(" <> T.intercalate ", " params <> ")" <> maybe "" (": " <>) ret,
      sigParams = offsets (utf16 name + 1) params,
      sigDoc = doc,
      sigActive = Nothing
    }
  where
    offsets _ [] = []
    offsets at (p : rest) = (at, at + utf16 p) : offsets (at + utf16 p + 2) rest
    utf16 = T.foldl' (\n c -> n + if fromEnum c > 0xFFFF then 2 else 1) 0

-- | The text of a span of a source.
spanText :: Text -> S.Span -> Text
spanText src (S.Span (S.Position _ l1 c1) (S.Position _ l2 c2)) =
  let ls = take (l2 - l1 + 1) (drop (l1 - 1) (T.splitOn "\n" src))
   in case ls of
        [one] -> T.take (c2 - c1) (T.drop (c1 - 1) one)
        _ ->
          T.intercalate
            "\n"
            ( [T.drop (c1 - 1) l | l <- take 1 ls]
                <> take (length ls - 2) (drop 1 ls)
                <> [T.take (c2 - 1) l | l <- drop (length ls - 1) ls]
            )
spanText _ S.NoSpan = ""
