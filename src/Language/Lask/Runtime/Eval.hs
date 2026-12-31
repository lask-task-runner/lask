{-# LANGUAGE OverloadedStrings #-}

-- | Tree-walking evaluator over the core language (spec chapter 8).
module Language.Lask.Runtime.Eval
  ( RtCtx (..),
    mkRtCtx,
    withStepLimit,
    StepLimitExceeded (..),
    evalCore,
    applyValue,
    applyDeclared,
    topValue,
    castValue,
    castValueEither,
    indefiniteArticle,
    CastMismatch (..),
    renderCastMismatch,
  )
where

import Control.Concurrent.Async (waitCatch)
import Control.Exception (Exception, catch, throwIO)
import Control.Monad (foldM, when)
import Data.Char (isLower, isUpper, toLower)
import Data.Time.Clock (getCurrentTime)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import qualified Data.Vector as V
import Language.Lask.Builtins.Impl (CommandRunner, RtHooks (..), callBuiltin)
import Language.Lask.Obs.ExecLog (LogSink)
import Language.Lask.Runtime.AsyncTrack (AsyncTracker (..))
import Language.Lask.Runtime.Guard (Bound, guardWith)
import Language.Lask.Core.AST
import Language.Lask.Elaborate (CoreDecl (..), CoreProgram (..))
import Language.Lask.ErrorCode
import Language.Lask.Obs.Events
import Language.Lask.Runtime.Context (Runtime (..))
import Language.Lask.Runtime.Secrets (maskSecrets, maskSecretsJson)
import Language.Lask.Runtime.Value
import Language.Lask.Serialize (functionRefJson, valueToJson)
import Language.Lask.Span (Position (..), Span (..))
import Language.Lask.Types (Field (..), Type (..), renderType, requiredNames)

data RtCtx = RtCtx
  { -- | The state of the run this evaluation belongs to (issue #285).
    rtRuntime :: Runtime,
    rtProgram :: CoreProgram,
    rtTopCache :: IORef (Map (FilePath, Text) Value),
    rtStdin :: Text,
    rtHooks :: RtHooks,
    rtTraceId :: TraceId,
    rtEmit :: EventSink,
    -- | The steps left to an evaluation that is bounded (spec 10.11),
    -- or Nothing for a run, which is not.
    rtSteps :: Maybe (IORef Int),
    -- | The span calls are made in (spec 12.10): the function call
    -- being evaluated, or the run itself.
    rtSpan :: Maybe SpanId,
    -- | The command runner for each span, so that a command's span has
    -- the call that ran it as its parent. Nothing leaves
    -- 'hookRunCommand' as it is.
    rtRunnerIn :: Maybe (Maybe SpanId -> CommandRunner),
    -- | The sink of @log@ for each span, so that a line is exported
    -- with the call it was written in (12.11). Nothing leaves
    -- 'hookLog' as it is.
    rtLogIn :: Maybe (Maybe SpanId -> LogSink),
    -- | The terms of the access constraints that cover the code of a
    -- top-level declaration (spec 10.11): its module's and its own.
    rtBounds :: (FilePath, Text) -> [Bound],
    -- | The top-level declaration whose code is being evaluated, which
    -- owns the lambdas it writes.
    rtOwner :: Maybe (FilePath, Text)
  }

-- | An evaluation bounded by 'withStepLimit' took more steps than it
-- was given.
data StepLimitExceeded = StepLimitExceeded
  deriving (Show)

instance Exception StepLimitExceeded

-- | Bound the evaluations made through the context to @n@ steps (spec
-- 10.11): one for each core expression evaluated, and one for each
-- element or character of a string, array or map that interpolation or
-- a built-in function produces.
withStepLimit :: Int -> RtCtx -> IO RtCtx
withStepLimit n ctx = do
  r <- newIORef n
  pure ctx {rtSteps = Just r}

-- | Take @k@ steps, failing once more are taken than are left.
spend :: RtCtx -> Int -> IO ()
spend ctx k = case rtSteps ctx of
  Nothing -> pure ()
  Just r -> do
    left <- readIORef r
    let left' = left - k
    modifyIORef' r (const left')
    when (left' < 0) (throwIO StepLimitExceeded)

-- | The steps a produced value costs: its elements or characters.
sizeOf :: Value -> Int
sizeOf v = case v of
  VString t -> T.length t
  VArray xs -> V.length xs
  VMap m -> Map.size m
  _ -> 0

-- | The size of what a built-in is about to produce, where its
-- arguments say it and its inputs do not: these are charged before the
-- value is made, so a bounded evaluation never makes a value larger
-- than its bound.
producedSize :: Text -> [Value] -> Int
producedSize name args = case (name, args) of
  ("range", [VNumber a, VNumber b]) -> clampInt (realToFrac b - realToFrac a :: Double)
  ("repeat", [VString s, VNumber n]) -> clampInt (realToFrac n * fromIntegral (T.length s) :: Double)
  ("pad_start", [VString _, VNumber w, VString _]) -> clampInt (realToFrac w :: Double)
  ("pad_end", [VString _, VNumber w, VString _]) -> clampInt (realToFrac w :: Double)
  _ -> 0
  where
    clampInt d
      | d <= 0 || isNaN d = 0
      | d >= fromIntegral (maxBound :: Int) = maxBound
      | otherwise = ceiling d

mkRtCtx :: Runtime -> CoreProgram -> Text -> RtHooks -> IO RtCtx
mkRtCtx rt prog stdinText hooks = do
  cache <- newIORef Map.empty
  traceId <- newTraceId
  pure (RtCtx rt prog cache stdinText hooks traceId noSink Nothing Nothing Nothing Nothing (const []) Nothing)

-- | Top-level values are evaluated once, on first reference.
topValue :: RtCtx -> (FilePath, Text) -> IO Value
topValue ctx key = do
  cache <- readIORef (rtTopCache ctx)
  case Map.lookup key cache of
    Just v -> pure v
    Nothing -> case Map.lookup key (cpDecls (rtProgram ctx)) of
      Just cd -> do
        v <- evalCore (enterDecl ctx key Nothing) Map.empty (cdCore cd)
        modifyIORef' (rtTopCache ctx) (Map.insert key v)
        pure v
      Nothing ->
        internal ("missing top-level declaration: " <> T.pack (show key))

-- | Enter the code of a top-level declaration (spec 10.11): the access
-- constraints that cover it join those that cover the code it is
-- entered from, so that a use is held at run time to every constraint
-- of a declaration being evaluated when it runs — each call in
-- progress, and the declaration that wrote the lambda being run.
enterDecl :: RtCtx -> (FilePath, Text) -> Maybe Text -> RtCtx
enterDecl ctx key name =
  ctx
    { rtOwner = Just key,
      rtHooks = (rtHooks ctx) {hookGuard = guardWith (rtBounds ctx key) name (hookGuard (rtHooks ctx))}
    }

-- | The name a declared function is reported by in a guard's trail;
-- none for an anonymous lambda.
named :: Lam -> Maybe Text
named lam
  | T.isPrefixOf "<" (lamName lam) = Nothing
  | otherwise = Just (lamName lam)

evalCore :: RtCtx -> Scope -> Core -> IO Value
evalCore ctx scope c = case rtSteps ctx of
  Nothing -> evalNode ctx scope c
  Just _ -> spend ctx 1 >> evalNode ctx scope c

evalNode :: RtCtx -> Scope -> Core -> IO Value
evalNode ctx scope (Core sp f) = case f of
  CNull -> pure VNull
  CBool b -> pure (VBool b)
  CNumber n -> pure (VNumber n)
  CStrLit t -> pure (VString t)
  CStr parts -> do
    t <- T.concat <$> mapM part parts
    case rtSteps ctx of
      Nothing -> pure ()
      Just _ -> spend ctx (T.length t)
    pure (VString t)
    where
      part (CPText t) = pure t
      part (CPExpr c) = stringify <$> evalCore ctx scope c
  CVar (LocalRef n) -> case Map.lookup n scope of
    Just v -> pure v
    Nothing -> internal ("unbound local: " <> n)
  CVar (TopRef p n) -> topValue ctx (p, n)
  CVar (BuiltinRef "stdin") -> pure (VString (rtStdin ctx))
  CVar (BuiltinRef b) -> pure (VBuiltin b)
  CVar (InstRef _ n _) -> internal ("unspecialized reference to " <> n)
  CArray es -> VArray . V.fromList <$> mapM (evalCore ctx scope) es
  CMapLit kvs -> stringMap . Map.fromList <$> mapM evalKv kvs
  CRecordLit kvs -> VRecord . Map.fromList <$> mapM evalKv kvs
  CLam lam -> pure (VClosure (Closure lam scope (rtOwner ctx)))
  CApp fn pos kw -> at $ do
    fv <- evalCore ctx scope fn
    posVs <- mapM (evalCore ctx scope) pos
    kwVs <- mapM (\(n, c) -> (,) n <$> evalCore ctx scope c) kw
    (if calledByName fn then applyDeclared else applyValue) ctx fv posVs kwVs
  CDot c fld -> do
    v <- evalCore ctx scope c
    case v of
      VRecord m -> case Map.lookup fld m of
        Just x -> pure x
        -- The checker admits a missing key only for an optional field
        -- (spec 4.2), which reads as null (6.8).
        Nothing -> pure VNull
      _ -> internal "field access on a non-record"
  CIndex kind c i -> at $ do
    container <- evalCore ctx scope c
    idx <- evalCore ctx scope i
    case (kind, container, idx) of
      (IdxArray, VArray xs, VNumber n) ->
        let len = V.length xs
         in case toBoundedInteger n :: Maybe Int of
              Just k | k >= 0 && k < len -> pure (xs V.! k)
              _ ->
                throwIO . runtimeFailure ERuntimeAccess $
                  "array index out of range: " <> formatNumber n <> " (length " <> T.pack (show len) <> ")"
      (IdxMap, VMap m, kv) | Just k <- valueKey kv -> case Map.lookup k m of
        Just v -> pure v
        Nothing -> throwIO (runtimeFailure ERuntimeAccess ("key not found: '" <> keyText k <> "'"))
      (IdxRecord, VRecord m, VString k) -> case Map.lookup k m of
        Just v -> pure v
        Nothing -> internal ("missing record field: " <> k)
      _ -> internal "malformed index access"
  CIf c t e -> do
    cond <- evalCore ctx scope c
    case cond of
      VBool True -> evalCore ctx scope t
      VBool False -> evalCore ctx scope e
      _ -> internal "non-boolean condition"
  CAnd a b -> do
    av <- evalCore ctx scope a
    case av of
      VBool False -> pure (VBool False)
      VBool True -> evalCore ctx scope b
      _ -> internal "non-boolean operand of &&"
  COr a b -> do
    av <- evalCore ctx scope a
    case av of
      VBool True -> pure (VBool True)
      VBool False -> evalCore ctx scope b
      _ -> internal "non-boolean operand of ||"
  CNot a -> do
    av <- evalCore ctx scope a
    case av of
      VBool b -> pure (VBool (not b))
      _ -> internal "non-boolean operand of !"
  CBin op a b -> do
    av <- evalCore ctx scope a
    bv <- evalCore ctx scope b
    -- Only a division fails (by zero); the rest stay off the handler.
    (if op == PDiv then at else id) (binOp ctx op av bv)
  CDo stmts -> go scope VVoid stmts
    where
      go _ acc [] = pure acc
      go sc _ (CSBind n c : rest) = do
        v <- evalCore ctx sc c
        go (Map.insert n v sc) v rest
      go sc _ (CSExpr c : rest) = do
        v <- evalCore ctx sc c
        go sc v rest
  CAwait c -> at $ do
    v <- evalCore ctx scope c
    case v of
      VAsync (AsyncHandle a) -> do
        trackAwaited (hookAsync (rtHooks ctx)) a
        r <- waitCatch a
        case r of
          Right x -> pure x
          -- The failure is re-raised as it was, as if the computation
          -- had run in place (spec 6.3, 8.6).
          Left ex -> throwIO ex
      _ -> internal "await on a non-handle"
  CEnv kind args -> do
    params <- mapM evalKv args
    -- An option given null is not set (spec 8.8), so it is left out
    -- of the value: an environment equals the same one written
    -- without it.
    pure (VEnv (EnvValue kind (Map.fromList [(k, v) | (k, v) <- params, case v of VNull -> False; _ -> True])))
  CRunnable base args -> at $ do
    b <- evalCore ctx scope base
    params <- mapM evalKv args
    case b of
      VEnv ev -> either throwIO (pure . VEnv) (withRunOptions ev params)
      _ -> internal "runnable of a non-environment"
  CCast c ty -> at $ do
    v <- evalCore ctx scope c
    castValue ty v
  CIsType c ty -> do
    v <- evalCore ctx scope c
    pure (VBool (matchesType ty v))
  CCheck c k what -> at $ do
    v <- evalCore ctx scope c
    checkContract ctx scope what k v
    pure v
  CHolds c k -> do
    v <- evalCore ctx scope c
    VBool . isNothing <$> violation ctx scope k v
  where
    evalKv (n, c) = (,) n <$> evalCore ctx scope c
    -- Whether the parameter information of the function is known where
    -- it is called (spec 7.5): that of a declaration or of a lambda
    -- called where it is written. A declaration that holds a function
    -- made elsewhere has none.
    calledByName fn = case coreF fn of
      CLam _ -> True
      CVar (TopRef p n) -> isJust (cdParams =<< Map.lookup (p, n) (cpDecls (rtProgram ctx)))
      _ -> False
    -- A failure out of this expression is at it, unless it is at an
    -- expression inside (spec 12.4).
    at act = act `catch` (throwIO . failedAt sp)

-- | A call through a function value: a variadic parameter is one
-- parameter of the function's type, an array, and is given as one
-- positional argument (spec 6.1, 7.5).
applyValue :: RtCtx -> Value -> [Value] -> [(Text, Value)] -> IO Value
applyValue = applyWith False

-- | A call of a declaration by its name, whose positional arguments
-- past the positional parameters are collected into the variadic one
-- (spec 7.5).
applyDeclared :: RtCtx -> Value -> [Value] -> [(Text, Value)] -> IO Value
applyDeclared = applyWith True

-- | Function application (spec 8.3): bind positionals and the
-- variadic parameter, collecting the tail or given as an array, then
-- bind keyword parameters in declaration order — unbound ones evaluate
-- their defaults in an environment containing the parameters bound so
-- far.
applyWith :: Bool -> RtCtx -> Value -> [Value] -> [(Text, Value)] -> IO Value
applyWith collects ctx fv pos kw = case fv of
  VClosure (Closure lam captured owner) -> instrument (maybe ctx (\k -> enterDecl ctx k (named lam)) owner) lam pos $ \inner -> do
    let nPos = length (lamPositional lam)
    when (length pos < nPos) $
      throwIO . runtimeFailure ERuntimeAccess $
        "not enough arguments for " <> lamName lam
    let (bound, extra) = splitAt nPos pos
        scope1 = foldr (uncurry Map.insert) captured (zip (lamPositional lam) bound)
    scope2 <- case lamVariadic lam of
      Just v
        | collects -> pure (Map.insert v (VArray (V.fromList extra)) scope1)
        | [xs] <- extra -> pure (Map.insert v xs scope1)
        | otherwise ->
            throwIO . runtimeFailure ERuntimeAccess $
              "expected one array for '" <> v <> "' of " <> lamName lam
      Nothing -> do
        when (not (null extra)) $
          throwIO . runtimeFailure ERuntimeAccess $
            "too many arguments for " <> lamName lam
        pure scope1
    scope3 <-
      foldM
        ( \sc (name, defCore) -> case (lookup name kw, defCore) of
            (Just v, _) -> pure (Map.insert name v sc)
            (Nothing, Just d) -> do
              v <- evalCore inner sc d
              pure (Map.insert name v sc)
            -- The checker binds a required keyword parameter at every
            -- call (7.5), so only a call it did not see can get here.
            (Nothing, Nothing) ->
              throwIO . runtimeFailure ERuntimeAccess $
                "missing keyword argument '" <> name <> "' for " <> lamName lam
        )
        scope2
        (lamKeywords lam)
    -- Every parameter is bound, defaults included, before a refined
    -- one is checked, so a predicate may read those declared before
    -- it (spec 4.7, 8.3).
    sequence_
      [ checkContractShown (pcSecret pc) inner scope3 ("parameter '" <> pcName pc <> "' of " <> shownName lam) (pcContract pc) v
      | pc <- lamChecks lam,
        Just v <- [Map.lookup (pcName pc) scope3]
      ]
    evalCore inner scope3 (lamBody lam)
  VBuiltin name -> do
    case rtSteps ctx of
      Nothing -> callBuiltin (applyValue ctx) (rtRuntime ctx) (rtHooks ctx) name pos kw
      Just _ -> do
        let before = producedSize name pos
        spend ctx before
        v <- callBuiltin (applyValue ctx) (rtRuntime ctx) (rtHooks ctx) name pos kw
        when (before == 0) (spend ctx (sizeOf v))
        pure v
  other ->
    throwIO . runtimeFailure ERuntimeAccess $
      "cannot call a value of type " <> typeNameOf other

-- | A function as a message names it: one a block binds by that name,
-- and another anonymous one by what made it.
shownName :: Lam -> Text
shownName lam | Just n <- lamCalled lam = n
shownName lam = case T.stripPrefix "<" (lamName lam) of
  Just rest -> T.takeWhile (\ch -> ch /= '@' && ch /= '>') rest
  Nothing -> lamName lam

-- | Check a value against a contract (spec 4.7): nothing when it
-- satisfies it, and otherwise the failure @E-RUNTIME-REFINEMENT@,
-- naming the predicate, the value, masked (12.8), and what was checked.
checkContract :: RtCtx -> Scope -> Text -> Contract -> Value -> IO ()
checkContract = checkContractShown False

-- | 'checkContract', for a value that is a secret (6.10) when the flag
-- is set: a parameter marked @!!@ is registered only by its body, so
-- its value is not shown at all.
checkContractShown :: Bool -> RtCtx -> Scope -> Text -> Contract -> Value -> IO ()
checkContractShown secret ctx scope what k v = do
  r <- violation ctx scope k v
  case r of
    Nothing -> pure ()
    Just (path, (name, p), bad) -> do
      shown <- if secret then pure "<secret>" else maskSecrets (runtimeSecrets (rtRuntime ctx)) (renderRefuted bad)
      throwIO . runtimeFailure ERuntimeRefinement $
        what
          <> (if null path then "" else " at " <> T.dropWhile (== '.') (T.concat [if "[" `T.isPrefixOf` c then c else "." <> c | c <- path]))
          <> " is "
          <> shown
          <> ", which "
          <> ( case name of
                 _ | T.null p -> "does not satisfy any member of its type"
                 Just n -> "is not " <> indefiniteArticle n <> " " <> n <> " (it does not satisfy '" <> p <> "')"
                 Nothing -> "does not satisfy '" <> p <> "'"
             )

-- | The article a type's name takes, by how its first letter is read
-- aloud, close enough for the names types are given:
--
-- * a name that begins with a capital letter not followed by a small
--   one, a single letter (@R@) or an acronym (@URL@, @SSHKey@), is
--   read letter by letter, and takes "an" when the name of its first
--   letter begins with a vowel sound: A E F H I L M N O R S X (an R,
--   an SSHKey, a URL);
-- * any other name takes "an" when it begins with a vowel letter,
--   A E I O U (an Email, a Port), except a U read as "you" (a User,
--   a Unit, a Uuid, a Url: a U before a vowel, before one consonant
--   and then a vowel, or before "rl", other than the "un" of an
--   Unknown, which is read as you only in "uni") and a word
--   that begins with "one" or "eu" (a OneShot, a EuroPrice).
indefiniteArticle :: Text -> Text
indefiniteArticle n = case T.unpack n of
  c : rest
    | isUpper c, all (not . isLower) (take 1 rest) -> if c `elem` ("AEFHILMNORSX" :: String) then "an" else "a"
    | readAsYou (map toLower (c : rest)) -> "a"
    | toLower c `elem` ("aeiou" :: String) -> "an"
  _ -> "a"
  where
    vowel = (`elem` ("aeiou" :: String))
    readAsYou w = case w of
      'o' : 'n' : 'e' : _ -> True
      'e' : 'u' : _ -> True
      'u' : 'n' : 'i' : _ -> True
      'u' : 'n' : _ -> False
      'u' : 'r' : 'l' : _ -> True
      'u' : x : _ | vowel x -> True
      'u' : x : y : _ -> not (vowel x) && vowel y
      _ -> False

-- | A value in a refinement failure: a string as a literal writes it,
-- a scalar as interpolation does, and anything else as JSON, cut short.
renderRefuted :: Value -> Text
renderRefuted v
  | T.length t > 60 = T.take 57 t <> "..."
  | otherwise = t
  where
    t = case v of
      VString s -> quoteString s
      VNumber _ -> stringify v
      VBool _ -> stringify v
      VNull -> stringify v
      _ -> TE.decodeUtf8 (BL.toStrict (A.encode (valueToJson v)))

-- | The first part of a value that breaks a contract: where it is in
-- the value, the predicate it breaks, and the part itself. A
-- predicate is evaluated in the scope it was written in, with @it@
-- the value (spec 4.7). A part of a shape the contract does not
-- describe, which only a value of another type can be, is not checked
-- here: what checks the type says so.
violation :: RtCtx -> Scope -> Contract -> Value -> IO (Maybe ([Text], (Maybe Text, Text), Value))
violation ctx scope = go []
  where
    go path k v = case (k, v) of
      (KWhere _ p c inner name, _) -> do
        r <- maybe (pure Nothing) (\i -> go path i v) inner
        case r of
          Just bad -> pure (Just bad)
          Nothing -> do
            b <- evalCore ctx (Map.insert "it" v scope) c
            pure $ case b of
              VBool True -> Nothing
              _ -> Just (path, (name, p), v)
      (KArray e, VArray xs) -> firstOf [(path <> [T.pack ("[" <> show i <> "]")], e, x) | (i, x) <- zip [0 :: Int ..] (V.toList xs)]
      (KMap e, VMap m) -> firstOf [(path <> [n], e, x) | (n, x) <- textKeyed m]
      (KMap e, VRecord m) -> firstOf [(path <> [n], e, x) | (n, x) <- Map.toList m]
      (KRecord fs, VRecord m) -> firstOf [(path <> [n], e, x) | (n, e) <- fs, Just x <- [Map.lookup n m]]
      (KRecord fs, VMap m) -> firstOf [(path <> [n], e, x) | (n, e) <- fs, Just x <- [Map.lookup (KStr n) m]]
      (KUnion ms, _) -> do
        let candidates = [c | (t, c) <- ms, matchesType t v]
        rs <- mapM (maybe (pure Nothing) (\c -> go path c v)) candidates
        pure $ case (candidates, rs) of
          (_, _) | any isNothing rs && not (null rs) -> Nothing
          (_, Just bad : _) -> Just bad
          _ -> Just (path, (Nothing, ""), v)
      _ -> pure Nothing
    firstOf [] = pure Nothing
    firstOf ((p, e, x) : rest) = go p e x >>= maybe (firstOf rest) (pure . Just)

-- | Call-boundary instrumentation (spec 12.3, 12.5): emit
-- CallEvent\/ReturnEvent\/FailEvent for declared functions and push a
-- stack frame onto propagating failures. A FailEvent is emitted even
-- when the failure is caught further out (12.5). Anonymous internal
-- lambdas (names in angle brackets) are not observed.
--
-- A declared function's call is a span (12.10): its body is evaluated
-- in a context whose calls and commands have it as their parent.
instrument :: RtCtx -> Lam -> [Value] -> (RtCtx -> IO Value) -> IO Value
instrument ctx lam args action
  | isAnonymous = action ctx `catch` \lf -> throwIO (pushFrame (frameLabel lf) lf)
  | otherwise = do
      spanId <- newSpanId
      let inner =
            ctx
              { rtSpan = Just spanId,
                rtHooks =
                  let withRunner h = maybe h (\at -> h {hookRunCommand = at (Just spanId)}) (rtRunnerIn ctx)
                      withLog h = maybe h (\at -> h {hookLog = at (Just spanId)}) (rtLogIn ctx)
                   in withLog (withRunner (rtHooks ctx))
              }
          emit = emitIn spanId
      emit EvCall [("args", summarizeArgs)]
      r <-
        action inner `catch` \lf -> do
          emit EvFail [("error", summarizeValue (lfError lf))]
          throwIO (pushFrame (frameLabel lf) lf)
      emit EvReturn [("result", summarizeValue r)]
      pure r
  where
    isAnonymous = T.isPrefixOf "<" (lamName lam)
    frameLabel = stackFrame lam
    summarizeArgs = summarizeValue (VArray (V.fromList args))
    -- Arguments, results and errors are masked as the event is made
    -- (spec 12.8): a secret passed to a function is in its CallEvent.
    emitIn spanId kind payload = do
      now <- getCurrentTime
      masked <- traverse (traverse (maskSecretsJson (runtimeSecrets (rtRuntime ctx)))) payload
      rtEmit ctx (Event kind (rtTraceId ctx) now (functionRefJson lam) masked spanId (rtSpan ctx))

binOp :: RtCtx -> PrimOp -> Value -> Value -> IO Value
binOp _ op a b = case op of
  PEq -> pure (VBool (valueEq a b))
  PNe -> pure (VBool (not (valueEq a b)))
  _ -> case (a, b) of
    (VNumber x, VNumber y) -> case op of
      PAdd -> VNumber <$> arithResult "+" (x + y)
      PSub -> VNumber <$> arithResult "-" (x - y)
      PMul -> VNumber <$> arithResult "*" (x * y)
      PDiv
        | y == 0 -> throwIO (runtimeFailure ERuntimeDivByZero "division by zero")
        | otherwise -> VNumber <$> divNumber "/" x y
      PLt -> pure (VBool (x < y))
      PLe -> pure (VBool (x <= y))
      PGt -> pure (VBool (x > y))
      PGe -> pure (VBool (x >= y))
    -- Strings order by code point (spec 6.2, 15.4).
    (VString x, VString y) -> case op of
      PLt -> pure (VBool (x < y))
      PLe -> pure (VBool (x <= y))
      PGt -> pure (VBool (x > y))
      PGe -> pure (VBool (x >= y))
      _ -> internal "non-numeric operands"
    _ -> internal "non-numeric operands"

-- | Runtime type check for @cast@ (spec 15.8). Records and maps are
-- mutually accepted (structural conversion); @Any@ positions are
-- unchecked; failure is @E-RUNTIME-CAST@ with a path.
castValue :: Type -> Value -> IO Value
castValue ty v = case castValueEither ty v of
  Right v' -> pure v'
  Left cm -> throwIO (runtimeFailure ERuntimeCast ("cast failed" <> renderCastMismatch cm))

-- | Why a value does not satisfy a type check: the path to the
-- innermost offending part (empty when the value itself is of the
-- wrong kind), the type expected there, and the value found.
data CastMismatch = CastMismatch
  { cmPath :: [Text],
    cmExpected :: Type,
    cmGot :: Value
  }

-- | A mismatch as the tail of a message, written after a lead-in that
-- names the check that failed: @ at PATH@ when nested, then
-- @: expected T, got U@.
renderCastMismatch :: CastMismatch -> Text
renderCastMismatch cm =
  (if null (cmPath cm) then "" else " at " <> T.intercalate "." (cmPath cm))
    <> ": expected "
    <> renderType (cmExpected cm)
    <> ", got "
    <> typeNameOf (cmGot cm)

-- | The check and conversion of 'castValue' without its failure, for
-- callers that are not a @cast@ the user wrote and word the mismatch
-- themselves (spec 11.2).
castValueEither :: Type -> Value -> Either CastMismatch Value
castValueEither = go []
  where
    go :: [Text] -> Type -> Value -> Either CastMismatch Value
    go path ty v = case (ty, v) of
      (TyAny, _) -> pure v
      (TyNumber, VNumber _) -> pure v
      (TyString, VString _) -> pure v
      (TyBool, VBool _) -> pure v
      (TyNull, VNull) -> pure v
      -- A runnable with run options is not an environment (4.4).
      (TyEnvironment, VEnv e) | not (isRunnableOnly e) -> pure v
      (TyRunnable, VEnv _) -> pure v
      (TyArray t, VArray xs) ->
        VArray <$> V.imapM (\i x -> go (path <> [T.pack ("[" <> show i <> "]")]) t x) xs
      -- An object's keys are read as the key type (15.8): a string as
      -- itself, and as a number only when it is a number's canonical
      -- text.
      (TyMap kt t, VMap m)
        | Just ks <- traverse (castKey kt) (Map.keys m) ->
            VMap . Map.fromList <$> sequence [(,) k' <$> go (path <> [keyText k]) t x | (k', (k, x)) <- zip ks (Map.toAscList m)]
      (TyMap kt t, VRecord m)
        | Just ks <- traverse (castKey kt . KStr) (Map.keys m) ->
            VMap . Map.fromList <$> sequence [(,) k' <$> go (path <> [k]) t x | (k', (k, x)) <- zip ks (Map.toAscList m)]
      (TyRecord fields, VRecord m) -> castRecord path fields m
      (TyRecord fields, VMap m) | Just r <- stringKeyed m -> castRecord path fields r
      -- Members are tried in the canonical order of 4.2 and the first
      -- that matches decides, which matters only where two of them can
      -- accept one value, as Record and Map can.
      (TyUnion ts, _) -> case filter (`matchesType` v) ts of
        (t : _) -> go path t v
        [] -> castFail path ty v
      _ -> castFail path ty v

    -- Every required field present, nothing outside the field set, and
    -- each value checked (spec 15.8). An optional field may be absent
    -- and is checked only where it is (4.2).
    castRecord path fields m
      | requiredNames fields `Set.isSubsetOf` Map.keysSet m,
        Map.keysSet m `Set.isSubsetOf` Map.keysSet fields =
          VRecord
            <$> Map.traverseWithKey
              (\k x -> go (path <> [k]) (fieldType (fields Map.! k)) x)
              m
      | otherwise =
          castFail path (TyRecord fields) (VRecord m)

    castFail :: [Text] -> Type -> Value -> Either CastMismatch a
    castFail path ty v = Left (CastMismatch path ty v)

-- | The check of 'castValue' as a predicate: the condition of a @case@
-- type head (spec 6.4), which tests without converting or failing.
matchesType :: Type -> Value -> Bool
matchesType ty v = case (ty, v) of
  (TyAny, _) -> True
  (TyNumber, VNumber _) -> True
  (TyString, VString _) -> True
  (TyBool, VBool _) -> True
  (TyNull, VNull) -> True
  (TyEnvironment, VEnv e) -> not (isRunnableOnly e)
  (TyRunnable, VEnv _) -> True
  (TyArray t, VArray xs) -> V.all (matchesType t) xs
  (TyMap kt t, VMap m) -> all (isJust . castKey kt) (Map.keys m) && all (matchesType t) (Map.elems m)
  (TyMap kt t, VRecord m) -> all (isJust . castKey kt . KStr) (Map.keys m) && all (matchesType t) (Map.elems m)
  (TyRecord fields, VRecord m) -> recordMatches fields m
  (TyRecord fields, VMap m) | Just r <- stringKeyed m -> recordMatches fields r
  (TyUnion ts, _) -> any (`matchesType` v) ts
  _ -> False
  where
    recordMatches fields m =
      requiredNames fields `Set.isSubsetOf` Map.keysSet m
        && Map.keysSet m `Set.isSubsetOf` Map.keysSet fields
        && and (Map.elems (Map.intersectionWith (matchesType . fieldType) fields m))

-- | A key read as a map's key type (spec 15.8): a string key as a
-- string, or as a number when it is a number's canonical text; a
-- number key as a number only.
castKey :: Type -> MapKey -> Maybe MapKey
castKey kt k = case (kt, k) of
  (TyString, KStr _) -> Just k
  (TyNumber, KNum _) -> Just k
  (TyNumber, KStr t) -> KNum <$> numberKey t
  _ -> Nothing

internal :: Text -> IO a
internal msg =
  throwIO (runtimeFailure ERuntimeAccess ("internal error: " <> msg))

-- | The stack frame of a function a failure leaves (spec 12.4): its
-- name and where in it the failure was, @deploy (main.lask:12:3)@. An
-- anonymous function is named after what made it, @lambda@, @async@ or
-- @try@, and a function a block declares by its name (shownName),
-- rather than by the generated name its position is in.
stackFrame :: Lam -> LaskFailure -> Text
stackFrame lam lf = shownName lam <> " (" <> T.pack (lamModule lam) <> pos <> ")"
  where
    pos = case lfAt lf of
      Just (Span (Position _ l c) _) -> ":" <> T.pack (show l) <> ":" <> T.pack (show c)
      _ -> ""
