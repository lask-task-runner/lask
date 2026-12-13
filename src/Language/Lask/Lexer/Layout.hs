{-# LANGUAGE OverloadedStrings #-}

-- | Newline-significance pass (spec 3.3 and 6.5).
--
-- The lexer emits every newline as a 'TNewline' token. This pass
-- removes the newlines that are /continuations/ rather than statement
-- or declaration terminators, and collapses runs of newlines, so the
-- parser can treat every remaining 'TNewline' as a terminator.
--
-- A newline is a continuation (dropped) when any of these holds
-- (spec 6.5):
--
--   * it occurs while a @(@, @[@ or object-literal @{@ is still open
--     (do\/if\/for\/try\/catch\/finally __block__ braces do /not/
--     suppress newlines: statements inside blocks are
--     newline-terminated);
--   * the previous token is a continuation token:
--     @=@, @,@, @:@, @?@, @->@, a binary operator, or @!@;
--   * the next token is a binary operator, @?@, @:@, @else@,
--     @catch@ or @finally@;
--   * it is before or after the @where@ of a refinement (spec 4.7): a
--     @where@ right after the end of a type, a type name or a closing
--     angle, which begins a line not followed by @=@ or @:@ (after the
--     @!!@ of an assumed refinement, if any), or ends one, alone or
--     with that @!!@;
--   * the next token is a @within@ or the @=@ (spec 5) while the header of a
--     top-level function or value declaration is open: the
--     declaration began with a name, not with a contextual keyword,
--     and has not reached its @=@ outside brackets. A newline there
--     would otherwise end a declaration that has no @=@, which is an
--     error, so no program that parses changes meaning;
--   * additionally, as normalization: at start of input and end of
--     input, right after a block @{@, right before @}@, and right
--     after @;@ (terminators there are optional per spec 5\/6.5).
--
-- A leading @(@ or @[@ on the next line never continues the previous
-- statement (spec 6.5), which is satisfied here simply because those
-- tokens are not continuation tokens.
--
-- A @case@ block (spec 6.4) is a block in both senses: its arms are
-- newline-terminated like statements, and a line-leading @else@ stays
-- a continuation inside it. The parser accepts an arm that carries no
-- terminator before @else@, so an @else@ arm may still begin a line,
-- and a nested @IfExpr@ may still put its @else@ block on the next
-- line.
--
-- The braces of a class or an instance declaration (spec 4.6) are a
-- block too: their members are newline-terminated. They are told by
-- the contextual keyword that begins the declaration, @class@ or
-- @instance@ at the start of a line (or after @export@ \/ @internal@),
-- when nothing but its header -- names and the tokens of a type --
-- stands between it and the @{@.
--
-- Other block braces are distinguished from object-literal braces by the
-- token immediately before @{@: @do@, @try@, @finally@, @else@,
-- @case@ (the condition form) and @)@ (the header close of
-- @if@\/@for@\/@catch@\/@case@) open blocks; braces in any other
-- position are object literals. The two can never occur
-- in the same position in valid programs, because an expression can
-- never directly follow another expression.
module Language.Lask.Lexer.Layout
  ( layout,
  )
where

import Language.Lask.Lexer.Token

data Delim = DParen | DBracket | DObj | DBlock
  deriving (Show, Eq)

layout :: [Spanned Token] -> [Spanned Token]
layout = go False False False [] Nothing Nothing
  where
    -- @header@: within the header of a class or an instance, whose
    -- brace opens a block. @refining@: the previous token is the
    -- @where@ of a refinement, or the @!!@ right after it that makes
    -- the refinement assumed. @signature@: within the header of a
    -- top-level function or value declaration, before its @=@.
    go :: Bool -> Bool -> Bool -> [Delim] -> Maybe Token -> Maybe Token -> [Spanned Token] -> [Spanned Token]
    go _ _ _ _ _ _ [] = []
    go header refining signature stack prev2 prev (t : rest)
      | TNewline <- spannedValue t =
          let rest' = dropWhile ((== TNewline) . spannedValue) rest
           in if not refining
                && not (refinementNext prev2 prev rest')
                && not (signature && null stack && signatureNext rest')
                && keepNewline stack prev2 prev rest'
                then t : go False False False stack prev (Just TNewline) rest'
                else go header refining signature stack prev2 prev rest'
      | otherwise =
          let v = spannedValue t
              stack'
                | header && v == TLBrace = DBlock : stack
                | otherwise = updateStack stack prev v
              header'
                | null stack, declStart prev, v `elem` [TLowerId "class", TLowerId "instance"] = True
                | header = inHeader v
                | otherwise = False
              refining'
                | v == whereWord = typeEnd prev2 prev
                | v == TBangBang = refining
                | otherwise = False
              signature'
                | null stack, declStart prev = case v of
                    TLowerId n -> n `notElem` ["class", "instance", "access", "within"]
                    _ -> False
                | null stack, v == TAssign = False
                | otherwise = signature
           in t : go header' refining' signature' stack' prev (Just v) rest

    whereWord = TLowerId "where"

    signatureNext next = case next of
      n : _ -> spannedValue n `elem` [TLowerId "within", TAssign]
      [] -> False

    -- Whether the previous token ends a type: a type name, or a
    -- closing angle of type arguments.
    typeEnd :: Maybe Token -> Maybe Token -> Bool
    typeEnd prev2 prev = case prev of
      Just (TUpperId _) -> True
      Just p -> isTypeClose p prev2
      Nothing -> False

    -- A line that begins with the @where@ of a refinement of the type
    -- the line before ends with: one not followed by @=@ or @:@, which
    -- would declare a value named @where@. The @!!@ of an assumed
    -- refinement is passed over, since @where!! = 1@ declares a secret
    -- value named @where@ (spec 6.10).
    refinementNext :: Maybe Token -> Maybe Token -> [Spanned Token] -> Bool
    refinementNext prev2 prev next = case map spannedValue next of
      w : after | w == whereWord, typeEnd prev2 prev -> take 1 (unmarked after) `notElem` [[TAssign], [TColon]]
      _ -> False
      where
        unmarked (TBangBang : ts) = ts
        unmarked ts = ts

    declStart prev = case prev of
      Nothing -> True
      Just TNewline -> True
      Just TSemi -> True
      Just (TKw KExport) -> True
      Just (TKw KInternal) -> True
      _ -> False

    -- What a class's or an instance's header is made of.
    inHeader v = case v of
      TLowerId _ -> True
      TUpperId _ -> True
      TDot -> True
      TColon -> True
      TComma -> True
      TPipe -> True
      TQuestion -> True
      TOp OpLt -> True
      TOp OpGt -> True
      TOp OpCompR -> True
      _ -> False

    keepNewline :: [Delim] -> Maybe Token -> Maybe Token -> [Spanned Token] -> Bool
    keepNewline stack prev2 prev next
      | d : _ <- stack, d /= DBlock = False
      | Nothing <- prev = False -- start of input
      | Just p <- prev, isContinuationEnd p, not (isTypeClose p prev2) = False
      | Just TSemi <- prev = False
      | Just TLBrace <- prev = False -- right after a block opener
      | n : _ <- next, startsContinuation (spannedValue n) = False
      | n : _ <- next, spannedValue n == TRBrace = False
      | [] <- next = False -- end of input
      | otherwise = True

    -- A line-end @>@ or @>>@ directly after a type name (or another
    -- closing angle) closes a generic type argument list, not a
    -- comparison\/composition: it terminates the declaration instead
    -- of continuing it. Type names ('TUpperId') cannot appear as
    -- expression operands, so this is unambiguous. @>=@ stays a
    -- continuation: its @=@ half starts the declaration body.
    isTypeClose :: Token -> Maybe Token -> Bool
    isTypeClose p prev2 = closingAngle p && maybe False typeCloseContext prev2
      where
        closingAngle (TOp OpGt) = True
        closingAngle (TOp OpCompR) = True
        closingAngle _ = False
        typeCloseContext (TUpperId _) = True
        typeCloseContext (TOp OpGt) = True
        typeCloseContext (TOp OpCompR) = True
        typeCloseContext (TOp OpLt) = True -- empty Record<>
        typeCloseContext TComma = True -- after a trailing comma: Record<a: T,>
        typeCloseContext _ = False

    updateStack :: [Delim] -> Maybe Token -> Token -> [Delim]
    updateStack stack prev v = case v of
      TLParen -> DParen : stack
      TLBracket -> DBracket : stack
      TLBrace -> classifyBrace prev : stack
      TRParen -> popIf DParen stack
      TRBracket -> popIf DBracket stack
      TRBrace -> popBrace stack
      _ -> stack

    classifyBrace :: Maybe Token -> Delim
    classifyBrace prev = case prev of
      Just (TKw KDo) -> DBlock
      Just (TKw KCase) -> DBlock -- the condition form: case { c -> e }
      Just (TKw KTry) -> DBlock
      Just (TKw KFinally) -> DBlock
      Just (TKw KElse) -> DBlock
      Just TRParen -> DBlock -- if (...) { / for (...) { / catch (e) {
      _ -> DObj

    popIf :: Delim -> [Delim] -> [Delim]
    popIf d (x : xs) | x == d = xs
    popIf _ s = s

    popBrace :: [Delim] -> [Delim]
    popBrace (x : xs) | x == DObj || x == DBlock = xs
    popBrace s = s
