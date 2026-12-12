{-# LANGUAGE OverloadedStrings #-}

-- | The checks of refinement types (spec 4.7) that need no run: a
-- constant that only computes (10.11) and breaks the predicate it is
-- held to is a static error, and an argument the command line gives
-- is checked before anything runs (11.2).
module Language.Lask.Core.Refine
  ( refinementDiagnostics,
    cliRefinementErrors,
  )
where

import Data.List (nub)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Language.Lask.Core.AST
import Language.Lask.Core.Access (staticFailure, staticValue)
import Language.Lask.Diagnostic (Advisory (..), Diagnostic, mkDiagnostic)
import Language.Lask.Elaborate (CoreDecl (..), CoreProgram (..), isTemplate)
import Language.Lask.ErrorCode (AdvisoryCode (..), ErrorCode (..), Stage (..))
import Language.Lask.Runtime.Value (LaskFailure (..), Value (..), stringKeyed)
import Language.Lask.Span (Span (NoSpan))
import Language.Lask.Types (Refinement (..))
import Language.Lask.Utils (snakeToKebab)

-- | Every constant of the program that only computes and breaks the
-- contract it is held to (spec 4.7): a value or result checked against
-- one, an argument of a call of a declared function, and the default
-- of a refined keyword parameter. What is not static is left to the
-- check at run time. Breaking a predicate held proved (@where@) is an
-- error, and one held assumed (@where!!@) an advisory.
refinementDiagnostics :: CoreProgram -> ([Diagnostic], [Advisory])
refinementDiagnostics core =
  ( nub [mkDiagnostic ETypeRefinement StageStatic sp msg | (Proved, sp, msg) <- found],
    nub [Advisory WRefinementRefuted sp msg | (Assumed, sp, msg) <- found]
  )
  where
    found = concat [concatMap site (universe (cdCore cd)) | cd <- Map.elems (cpDecls core), not (isTemplate cd)]
    site c = case coreF c of
      CCheck v k what -> violations [] what v k
      CApp (Core _ (CVar (TopRef p n))) pos kws
        | Just cd <- Map.lookup (p, n) (cpDecls core),
          CLam lam <- coreF (cdCore cd) ->
            concat
              [ violations (argBinds lam pos kws) (paramWhat lam pc) a (pcContract pc)
              | pc <- lamChecks lam,
                Just a <- [argOf lam pos kws (pcName pc)]
              ]
              -- The arguments past the positional parameters are the
              -- elements of the variadic one, each checked as its
              -- element type's contract says.
              <> concat
                [ violations (argBinds lam pos kws) (paramWhat lam pc <> " at [" <> T.pack (show i) <> "]") a e
                | pc <- lamChecks lam,
                  Just (pcName pc) == lamVariadic lam,
                  KArray e <- [pcContract pc],
                  (i, a) <- zip [0 :: Int ..] (drop (length (lamPositional lam)) pos)
                ]
      CLam lam ->
        concat
          [ violations (defaultBinds lam) ("the default of " <> paramWhat lam pc) d (pcContract pc)
          | pc <- lamChecks lam,
            Just (Just d) <- [lookup (pcName pc) (lamKeywords lam)]
          ]
      _ -> []
    violations binds what v k =
      [ (held, coreSpan v, msg)
      | held <- contractHeld k,
        Just k' <- [onlyHeld held k],
        Just msg <- [brokenStatically core binds what v k']
      ]
    -- What a call gives the parameters a predicate may read.
    argBinds lam pos kws = [(x, a) | x <- lamPositional lam <> map fst (lamKeywords lam), Just a <- [argOf lam pos kws x]]
    argOf lam pos kws x = case lookup x (zip (lamPositional lam) pos) of
      Just a -> Just a
      Nothing -> lookup x kws
    defaultBinds lam = [(x, d) | (x, Just d) <- lamKeywords lam]
    paramWhat lam pc = "parameter '" <> pcName pc <> "' of " <> fromMaybe (lamName lam) (lamCalled lam)

-- | The arguments the command line gives a function, checked against
-- the contracts of its refined parameters before anything runs (spec
-- 4.7, 11.2): a message for each that breaks its contract. A
-- predicate that reads a parameter the command line leaves to its
-- default is checked when the function is called.
cliRefinementErrors :: CoreProgram -> CoreDecl -> [(Text, Value)] -> [Text]
cliRefinementErrors core cd given = case coreF (cdCore cd) of
  CLam lam ->
    [ if pcSecret pc then what <> " does not satisfy " <> predicatesOf (pcContract pc) else msg
    | pc <- lamChecks lam,
      Just v <- [lookup (pcName pc) given],
      Just a <- [valueCore v],
      let what = "the argument " <> argName lam (pcName pc),
      Just msg <- [brokenStatically core binds what a (pcContract pc)]
    ]
  _ -> []
  where
    binds = [(x, c) | (x, v) <- given, Just c <- [valueCore v]]
    argName lam x
      | x `elem` lamPositional lam = "'" <> x <> "'"
      | otherwise = "--" <> snakeToKebab x

-- | The message of the check of a value that only computes against a
-- contract, when it fails; Nothing when it holds, or when the value or
-- the predicates are not static. The bindings are the parameters a
-- predicate may read, each bound to what gives it its value, and are
-- evaluated only where one reads them.
brokenStatically :: CoreProgram -> [(Text, Core)] -> Text -> Core -> Contract -> Maybe Text
brokenStatically core binds what v k = do
  let sp = coreSpan v
      reads' = readsOf k
      local x = Core sp (CVar (LocalRef x))
      stmts = [CSBind x c | (x, c) <- binds, x `Set.member` reads'] <> [CSBind valueName v]
  -- The value has to be one, before it is checked.
  _ <- staticValue core (Core sp (CDo (stmts <> [CSExpr (local valueName)])))
  lf <- staticFailure core (Core sp (CDo (stmts <> [CSExpr (Core sp (CCheck (local valueName) k what))])))
  case (lfCode lf, lfError lf) of
    (Just ERuntimeRefinement, VRecord m) | Just (VString msg) <- Map.lookup "message" m -> Just msg
    _ -> Nothing
  where
    -- No source program can write it (spec 7.6).
    valueName = "%value"

-- | The locals a contract's predicates read besides @it@.
readsOf :: Contract -> Set Text
readsOf k = case k of
  KWhere _ _ c inner _ -> Set.union (maybe Set.empty readsOf inner) (Set.fromList [x | CVar (LocalRef x) <- map coreF (universe c), x /= "it"])
  KArray c -> readsOf c
  KMap c -> readsOf c
  KRecord fs -> Set.unions (map (readsOf . snd) fs)
  KUnion ms -> Set.unions [readsOf c | (_, Just c) <- ms]

-- | The predicates of a contract, quoted, for a message.
predicatesOf :: Contract -> Text
predicatesOf k = T.intercalate " and " ["'" <> p <> "'" | p <- nub (contractPredicates k)]

-- | A core expression and everything in it.
universe :: Core -> [Core]
universe c = c : concatMap universe (coreChildren c)

-- | A value the command line gave, as a core literal.
valueCore :: Value -> Maybe Core
valueCore v = Core NoSpan <$> case v of
  VNull -> Just CNull
  VBool b -> Just (CBool b)
  VNumber n -> Just (CNumber n)
  VString s -> Just (CStrLit s)
  VArray xs -> CArray <$> mapM valueCore (V.toList xs)
  -- A map literal is keyed by strings (4.3); a number-keyed map has
  -- no literal.
  VMap m -> CMapLit <$> (mapM (traverse valueCore) . Map.toAscList =<< stringKeyed m)
  VRecord m -> CRecordLit <$> mapM (traverse valueCore) (Map.toAscList m)
  _ -> Nothing
