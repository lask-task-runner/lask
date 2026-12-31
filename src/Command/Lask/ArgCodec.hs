{-# LANGUAGE OverloadedStrings #-}

-- | CLI argument decoding and binding (spec 11.2): kebab-to-snake
-- name mapping, @--arg-decode@ modes and binding against the static
-- declaration parameter info.
module Command.Lask.ArgCodec
  ( ArgDecodeMode (..),
    OutputFormat (..),
    CliArg (..),
    parseArgDecodeMode,
    parseOutputFormat,
    parseCliArgs,
    isFlagType,
    flagNames,
    decodeArgValue,
    bindCliArgs,
    instantiateForCli,
    checkCliBounds,
  )
where

import Data.Bifunctor (first)
import Data.Char (isDigit)
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Elaborate (StaticParams (..))
import Language.Lask.Runtime.Eval (castValueEither, renderCastMismatch)
import Language.Lask.Runtime.Value (MapKey (..), Value (..), keyValue)
import Language.Lask.Number (numberText)
import Language.Lask.Serialize (JsonProblem (..), decodeJsonText)
import Language.Lask.Types
  ( Bound (..),
    NamedBound (..),
    ClassRef (..),
    Field (..),
    boundParts,
    classKey,
    nativeOrderable,
    orderableKey,
    renderBound,
    Type (..),
    applySubst,
    mkUnion,
    renderNamedBound,
    renderType,
    requiredField,
    satisfiesNamed,
    varDisplay,
  )
import Language.Lask.Suggest (suggest)
import Language.Lask.Utils (kebabToSnake, snakeToKebab)

data ArgDecodeMode = DecodeText | DecodeJson | DecodeAuto
  deriving (Show, Eq)

-- | What lask writes to stdout is written in (spec 11.3): text for
-- people, or JSON, compact or formatted.
data OutputFormat = OutputText | OutputJson | OutputPrettyJson
  deriving (Show, Eq)

parseArgDecodeMode :: String -> Maybe ArgDecodeMode
parseArgDecodeMode s = case s of
  "text" -> Just DecodeText
  "json" -> Just DecodeJson
  "auto" -> Just DecodeAuto
  _ -> Nothing

parseOutputFormat :: String -> Maybe OutputFormat
parseOutputFormat s = case s of
  "text" -> Just OutputText
  "json" -> Just OutputJson
  "pretty-json" -> Just OutputPrettyJson
  _ -> Nothing

-- | An argument as the command line gives it: a positional one, a
-- keyword one with its value, or a flag written without one, which
-- binds @true@ (spec 11.2).
data CliArg = CliPos Text | CliKw Text Text | CliFlag Text
  deriving (Show, Eq)

-- | Whether a keyword parameter of this type is a flag on the command
-- line (spec 11.2): @Bool@, or @Bool | Null@.
isFlagType :: Type -> Bool
isFlagType t = t == TyBool || t == mkUnion TyBool [TyNull]

-- | The keyword parameters that are flags.
flagNames :: StaticParams -> [Text]
flagNames ps = [n | (n, t) <- spKeywords ps, isFlagType t]

-- | Split raw tokens after the function name into positional and
-- keyword arguments: @--name value@, @--name=value@, and @-c value@
-- for single-character names (spec 11.2). No identifier starts with a
-- digit (3.2), so @-1@ is a negative number rather than a short form.
-- A flag (the parameter names given) takes the next token as its
-- value only when it is @true@ or @false@, and is otherwise @true@.
-- Any other name that ends the line is a 'CliFlag' too: whether the
-- declaration takes it, and as a flag, is for 'bindCliArgs' to say.
parseCliArgs :: [Text] -> [Text] -> Either Text [CliArg]
parseCliArgs flags = go
  where
    go [] = Right []
    go (tok : rest)
      | Just body <- T.stripPrefix "--" tok, not (T.null body) = named body rest
      | Just body <- T.stripPrefix "-" tok,
        T.length body == 1,
        not (isDigit (T.head body)) =
          named body rest
      | otherwise = (CliPos tok :) <$> go rest
    named body rest = case T.breakOn "=" body of
      (name, valueEq)
        | Just v <- T.stripPrefix "=" valueEq -> (CliKw (kebabToSnake name) v :) <$> go rest
      (name, "")
        | kebabToSnake name `elem` flags -> case rest of
            (v : rest')
              | v `elem` ["true", "false"] -> (CliKw (kebabToSnake name) v :) <$> go rest'
            _ -> (CliFlag (kebabToSnake name) :) <$> go rest
      -- With nothing after it, a name is left to 'bindCliArgs', which
      -- reports one the declaration does not take as unknown, and
      -- one that is not a flag as needing a value.
      (name, "") -> case rest of
        (v : rest') -> (CliKw (kebabToSnake name) v :) <$> go rest'
        [] -> Right [CliFlag (kebabToSnake name)]
      _ -> Left ("malformed keyword argument: '" <> body <> "'")

-- | Decode one raw argument (spec 11.2): @text@ = always String;
-- @json@ = must be JSON; @auto@ = JSON when possible, else String.
decodeArgValue :: ArgDecodeMode -> Text -> Either Text Value
decodeArgValue mode raw = case mode of
  DecodeText -> Right (VString raw)
  DecodeJson -> decoded (Left ("argument is not valid JSON: '" <> raw <> "'"))
  DecodeAuto -> decoded (Right (VString raw))
  where
    -- JSON that no value has, for a number beyond the range of Number
    -- (spec 4.1) or a key given twice (13.1), is refused, not read as
    -- the String it is spelled as.
    decoded notJson = case decodeJsonText raw of
      Right v -> Right v
      Left (NotJson _) -> notJson
      Left (DuplicateKey k) -> Left ("argument '" <> raw <> "' has an object with the key '" <> k <> "' more than once")
      Left (BeyondNumber n) -> Left ("argument '" <> raw <> "' has the number " <> numberText n <> ", outside the range of Number (about 1.8e308)")

-- | Bind decoded CLI arguments against the declaration parameter info
-- (spec 11.2): positionals in order (excess collected by a variadic
-- parameter), keywords by mapped name, defaults for the rest. Type
-- conformance is checked by the same runtime check as @cast@. A
-- failure carries its message and, for a keyword the declaration does
-- not take, the keyword options close to it (spec 14.3).
bindCliArgs ::
  StaticParams ->
  ArgDecodeMode ->
  [CliArg] ->
  Either (Text, [Text]) ([Value], [(Text, Value)])
bindCliArgs params mode cliArgs =
  let posRaw = [v | CliPos v <- cliArgs]
      kwRaw = [(n, a) | a <- cliArgs, n <- case a of CliKw k _ -> [k]; CliFlag k -> [k]; CliPos _ -> []]
      positional = spPositional params
      nPos = length positional
   in if any (\(_, t) -> t `elem` [TyEnvironment, TyRunnable]) positional
        then plain (Left "functions with Environment or Runnable positional parameters cannot be called from the CLI")
        else
          if length posRaw < nPos
            then
              plain . Left $
                "missing positional arguments: expected "
                  <> tshow nPos
                  <> ", got "
                  <> tshow (length posRaw)
            else
              if length posRaw > nPos && spVariadic params == Nothing
                then
                  plain . Left $
                    "too many positional arguments: expected "
                      <> tshow nPos
                      <> ", got "
                      <> tshow (length posRaw)
                else
                  let (boundRaw, extraRaw) = splitAt nPos posRaw
                      posTyped =
                        zip boundRaw (map snd positional)
                          <> case spVariadic params of
                            Just (_, elemTy) -> map (\v -> (v, elemTy)) extraRaw
                            Nothing -> []
                   in (,)
                        <$> plain (mapM (decodeAndCheck "argument") posTyped)
                        <*> (bindKw [] kwRaw >>= requireAll)
  where
    tshow :: Show a => a -> Text
    tshow = T.pack . show
    kwTypes = spKeywords params

    -- A keyword parameter as the CLI writes it (spec 11.2).
    flag n = "--" <> snakeToKebab n

    -- A failure with no correction to offer.
    plain = first (\m -> (m, []))

    -- A keyword parameter without a default has to be given (7.5).
    requireAll kws = case [n | n <- spRequired params, n `notElem` map fst kws] of
      n : _ -> plain (Left ("missing keyword argument: '" <> flag n <> "'"))
      [] -> Right kws

    bindKw acc [] = Right (reverse acc)
    bindKw acc ((n, arg) : rest)
      | n `elem` map fst acc = plain (Left ("duplicate keyword argument: '" <> flag n <> "'"))
      | otherwise = case lookup n kwTypes of
          Nothing ->
            Left
              ( "unknown keyword argument: '" <> flag n <> "'",
                map flag (suggest n (map fst kwTypes))
              )
          Just t
            | t `elem` [TyEnvironment, TyRunnable] ->
                plain (Left ("keyword parameter '" <> flag n <> "' has type " <> renderType t <> " and cannot be set from the CLI"))
            | otherwise -> do
                v <- case arg of
                  CliKw _ raw -> plain (decodeAndCheck ("keyword argument '" <> flag n <> "'") (raw, t))
                  -- Only a flag parses without a value, whatever the
                  -- decoding mode.
                  _
                    | isFlagType t -> Right (VBool True)
                    | otherwise -> plain (Left ("keyword argument '" <> flag n <> "' needs a value"))
                bindKw ((n, v) : acc) rest

    decodeAndCheck what (raw, ty) = do
      v <- decodeArgValue mode raw
      case castValueEither ty v of
        Right v' -> Right v'
        Left cm
          -- Auto mode decodes JSON without knowing the declared
          -- type, so a value like `true` or an all-digit string
          -- can decode to a non-String even when the parameter
          -- wants `String`. Spec 11.2: "in auto mode, when
          -- ambiguous, String takes precedence" - so retry as the
          -- literal raw text before giving up.
          | mode == DecodeAuto,
            Right v2 <- castValueEither ty (VString raw) ->
              Right v2
          -- The mismatch is worded here rather than reused from
          -- `cast`: the user wrote a command line, not a cast.
          | otherwise ->
              Left (what <> " '" <> raw <> "' does not fit the parameter type" <> renderCastMismatch cm)

-- | The parameters of a declaration with type parameters, as the CLI
-- binds them (spec 11.2): a parameter with a type bound at its bound,
-- and every other at @Any@. The CLI has no type to instantiate them
-- from, so it decodes against the widest type each admits, and a
-- named bound is checked afterwards against what was decoded
-- ('checkCliBounds').
instantiateForCli :: [Text] -> Map Text Bound -> StaticParams -> StaticParams
instantiateForCli vs bounds ps
  | null vs = ps
  | otherwise =
      StaticParams
        [(n, at t) | (n, t) <- spPositional ps]
        (fmap (fmap at) (spVariadic ps))
        [(n, at t) | (n, t) <- spKeywords ps]
        (spRequired ps)
  where
    at = textKeys . applySubst (Map.fromList [(v, widest v) | v <- vs])
    -- A map keyed by a type parameter reads its keys from a JSON
    -- object, whose keys are text (spec 11.2): String, where Any would
    -- be no key type.
    textKeys t = case t of
      TyMap TyAny e -> TyMap TyString (textKeys e)
      TyMap k e -> TyMap k (textKeys e)
      TyArray e -> TyArray (textKeys e)
      TyRecord fs -> TyRecord (Map.map (\f -> f {fieldType = textKeys (fieldType f)}) fs)
      TyUnion (u : us) -> mkUnion (textKeys u) (map textKeys us)
      _ -> t
    widest v = case Map.lookup v bounds of
      Just (BoundType b) -> b
      -- One that a parameter without an annotation gave rise to (4.3),
      -- with a named bound, takes the text as written: every named
      -- bound admits String, and a body that only interpolates or
      -- compares a value does not say it wants a number.
      Just (BoundNamed _) | implicitVar v -> TyString
      Just (BoundAll bs) | implicitVar v, all isNamed bs -> TyString
      _ -> TyAny

isNamed :: Bound -> Bool
isNamed b = case b of
  BoundNamed _ -> True
  _ -> False

-- | A type parameter that inference made (spec 4.3), not one the
-- source writes: its name carries a part no source can write.
implicitVar :: Text -> Bool
implicitVar = T.isSuffixOf "%"

-- | A type parameter with a named bound is instantiated from the
-- arguments the CLI decoded, as a call instantiates it from the types
-- of its arguments (spec 11.2): the arguments have to agree on one
-- type, and that type has to satisfy the bound.
--
-- A type parameter with a class bound (4.6) is instantiated the same
-- way, at a type the class has an instance for, and the result is the
-- type each such parameter was instantiated at: the specialization of
-- the declaration to run.
checkCliBounds :: Map (FilePath, Text) [Type] -> Map Text Bound -> StaticParams -> [Value] -> [(Text, Value)] -> Either Text [(Text, Type)]
checkCliBounds instances bounds params posVals kwVals = do
  mapM_ check [(v, nb) | (v, b) <- Map.toList bounds, BoundNamed nb <- boundParts b, nb /= BOrderable]
  concat <$> mapM dictAt [(v, b) | (v, b) <- Map.toList bounds, any isDict (boundParts b)]
  where
    -- A class, or orderable, which an instance may give a type.
    isDict p = case p of
      BoundClass _ -> True
      BoundNamed BOrderable -> True
      _ -> False
    has t p = case p of
      BoundClass c -> t `elem` Map.findWithDefault [] (classKey c) instances
      BoundNamed BOrderable -> nativeOrderable t || t `elem` Map.findWithDefault [] orderableKey instances
      _ -> True
    -- The CLI names the types of the instances, and those a parametric
    -- one gives one level deep (spec 11.2).
    lacking p = case p of
      BoundClass c -> "has no instance of " <> crName c <> " the command line can select"
      _ -> "is not " <> renderBound p <> " at a type the command line can select"
    dictAt (v, b) =
      let parts = filter isDict (boundParts b)
       in case nub (concat [evidence v t x | (t, x) <- slots]) of
            [t] -> case filter (not . has t) parts of
              [] -> Right [(v, t)]
              p : _ -> Left ("the arguments make " <> varDisplay v <> " " <> renderType t <> ", which " <> lacking p)
            -- Only a class needs the type said: orderable alone is
            -- asked for where the function orders by an instance.
            []
              | all (== BoundNamed BOrderable) parts -> Right []
              | otherwise -> Left ("the arguments do not say what " <> varDisplay v <> " is, and it has to be a type with " <> renderBound b)
            ts ->
              Left
                ( "the arguments give "
                    <> varDisplay v
                    <> " more than one type ("
                    <> T.intercalate ", " (map renderType ts)
                    <> "); it has to be one type that is "
                    <> renderBound b
                )
    (boundVals, extraVals) = splitAt (length (spPositional params)) posVals
    slots =
      zip (map snd (spPositional params)) boundVals
        <> [(elemTy, x) | Just (_, elemTy) <- [spVariadic params], x <- extraVals]
        <> [(t, x) | (n, x) <- kwVals, Just t <- [lookup n (spKeywords params)]]
    check (v, nb) = case nub (concat [evidence v t x | (t, x) <- slots]) of
      [] -> Right ()
      [t]
        | satisfiesNamed (const Nothing) nb t -> Right ()
        | otherwise ->
            Left ("the arguments make " <> varDisplay v <> " " <> renderType t <> ", which is not " <> renderNamedBound nb)
      ts ->
        Left
          ( "the arguments give "
              <> varDisplay v
              <> " more than one type ("
              <> T.intercalate ", " (map renderType ts)
              <> "); it has to be one "
              <> renderNamedBound nb
              <> " type"
          )

-- | The types a decoded value gives a type variable, where the
-- parameter's type places the variable.
evidence :: Text -> Type -> Value -> [Type]
evidence v pat val = case (pat, val) of
  (TyVar w, _) | w == v -> [valueType val]
  (TyArray p, VArray xs) -> concatMap (evidence v p) xs
  (TyMap pk p, VMap m) -> concatMap (evidence v pk . keyValue) (Map.keys m) <> concatMap (evidence v p) (Map.elems m)
  (TyRecord fs, VRecord m) ->
    concat [evidence v (fieldType f) x | (k, f) <- Map.toList fs, Just x <- [Map.lookup k m]]
  _ -> []

-- | The type of a decoded value, as a literal of it would infer (4.3):
-- a heterogeneous array is @Array<Any>@.
valueType :: Value -> Type
valueType val = case val of
  VNumber _ -> TyNumber
  VString _ -> TyString
  VBool _ -> TyBool
  VNull -> TyNull
  VArray xs -> TyArray (common (map valueType (foldr (:) [] xs)))
  VMap m -> TyMap (if all isNumberKey (Map.keys m) && not (Map.null m) then TyNumber else TyString) (common (map valueType (Map.elems m)))
  VRecord m -> TyRecord (Map.map (requiredField . valueType) m)
  _ -> TyAny
  where
    isNumberKey k = case k of
      KNum _ -> True
      KStr _ -> False
    common ts = case nub ts of
      [t] -> t
      _ -> TyAny
