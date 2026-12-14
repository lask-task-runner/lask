{-# LANGUAGE OverloadedStrings #-}

-- | Refinements proven (spec 4.7): where a value crosses into a refined
-- type — the value of an annotated declaration or binding, the result
-- of a function, an argument of a call of a declared function — what
-- the program knows of the value there is put to Z3, with the
-- predicate, in SMT-LIB 2.
--
-- What is known is what holds whenever the crossing is reached: the
-- branch conditions that lead to it, that what was evaluated before it
-- did not fail, the predicates of the parameters in scope and of the
-- results of the functions called, and what arithmetic and the
-- built-ins of the predicate fragment compute. Anything else is a
-- value about which nothing is known. Numbers are exact decimals
-- (4.1), so they are reals, and @/@, which rounds through doubles, is
-- a function about which nothing is known but that it does not divide
-- by zero.
--
-- A crossing is then one of three, each told of the predicates it is
-- held to proved (@where@) and of those it is held to assumed
-- (@where!!@) apart:
--
-- * proven: the predicate holds whenever it is reached, and nothing is
--   said;
-- * refuted: the predicate holds on no way it is reached: a static
--   error, @E-TYPE-REFINEMENT@, of a proved one, and an advisory,
--   @W-REFINEMENT-REFUTED@, of an assumed one;
-- * neither: a static error, @E-TYPE-REFINEMENT-UNPROVEN@, of a proved
--   one, with values under which the predicate fails when Z3 gives
--   some, and nothing of an assumed one.
--
-- The check at run time stays in every case: a proof is what the
-- checker says, not what the program relies on.
module Language.Lask.Core.Prove
  ( proveRefinements,
    Verdict (..),
    proveDecl,
  )
where

import Control.Monad (forM, forM_)
import Control.Monad.State.Strict (State, evalState, get, gets, modify, put)
import Data.List (inits, intersperse, nub, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Ratio (numerator)
import Text.Read (readMaybe)
import Data.Scientific (scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Language.Lask.Core.AST
import Language.Lask.Diagnostic (Advisory (..), Diagnostic, mkDiagnostic)
import Language.Lask.Elaborate (CoreDecl (..), CoreProgram (..), StaticParams (..), isTemplate)
import Language.Lask.ErrorCode (AdvisoryCode (..), ErrorCode (..), Stage (..))
import qualified Language.Lask.Prover.Affix as Affix
import Language.Lask.Prover.Integral (integral)
import Language.Lask.Prover.Regex (searchRegex, wholeRegex)
import Language.Lask.Number (fitNumber)
import Language.Lask.Prover.Smt (briefNumber, conjuncts, decimalValue, rationalValue, realLit, renderValue, simpler, strLit)
import Language.Lask.Prover.Z3 (Answer (..), resourceLimit, solve, solveLimited)
import Language.Lask.Number.Exact (quotient)
import Language.Lask.Runtime.Value (formatNumber, remainder)
import Language.Lask.Span (Span)
import Language.Lask.Types (Field (..), Refinement (..), Type (..))

-- | What became of a crossing.
data Verdict
  = Proven
  | -- | Values of the locals under which the predicate fails, as they
    -- are shown, when Z3 gives some that break it whatever is not
    -- known; Nothing otherwise.
    Unproven (Maybe [(Text, Text)])
  | -- | Z3 ran out of its bound of work before it could tell.
    OutOfLimit
  | Refuted
  deriving (Show, Eq)

-- | The errors and advisories of every crossing into a refined type in
-- the program.
proveRefinements :: CoreProgram -> ([Diagnostic], [Advisory])
proveRefinements core =
  let results = concat [judgeDecl core cd | cd <- Map.elems (cpDecls core), not (isTemplate cd)]
   in ( [mkDiagnostic ETypeRefinement StageStatic (obSpan ob) (refutedMessage ob r) | (ob, (Refuted, r)) <- results, obHeld ob == Proved]
          <> [mkDiagnostic ETypeRefinementUnproven StageStatic (obSpan ob) (unprovenMessage ob v) | (ob, (v, _)) <- results, obHeld ob == Proved, v /= Proven, v /= Refuted],
        [Advisory WRefinementRefuted (obSpan ob) (refutedMessage ob r) | (ob, (Refuted, r)) <- results, obHeld ob == Assumed]
      )

-- | The crossings of one declaration, each with its verdict.
proveDecl :: CoreProgram -> CoreDecl -> [(Obligation, Verdict)]
proveDecl core cd = [(ob, v) | (ob, (v, _)) <- judgeDecl core cd]

-- | What a refutation says beyond its verdict: the predicates it
-- breaks, and values of the locals it breaks them at, if any.
type Refutation = ([Text], Maybe [(Text, Text)])

-- | 'proveDecl', with the refutation of each crossing refuted.
judgeDecl :: CoreProgram -> CoreDecl -> [(Obligation, (Verdict, Refutation))]
judgeDecl core cd =
  let (obs, st) = evalState ((,) <$> (topDecl >> gets sObligations) <*> gets id) (initial core)
   in [(ob, judge st ob) | ob <- reverse obs]
  where
    topDecl = case coreF (cdCore cd) of
      CLam lam -> lambda emptyEnv (cdParams cd) [] lam
      _ -> () <$ tr emptyEnv (cdCore cd)

-- Messages ----------------------------------------------------------------

-- | A verdict with nothing refuted.
plain :: Verdict -> (Verdict, Refutation)
plain v = (v, ([], Nothing))

refutedMessage :: Obligation -> Refutation -> Text
refutedMessage ob (broken, values) =
  obWhat ob
    <> " can never satisfy "
    <> (if null broken then obPredicates ob else quoted broken)
    <> ": the check at run time fails on every way it is reached"
    <> case values of
      Just shown@(_ : _) -> ", as when " <> T.intercalate " and " [n <> " is " <> v | (n, v) <- shown]
      _ -> ""

-- | Predicates as a message names them.
quoted :: [Text] -> Text
quoted ps = T.intercalate " and " ["'" <> p <> "'" | p <- ps]

unprovenMessage :: Obligation -> Verdict -> Text
unprovenMessage ob verdict =
  obWhat ob
    <> " is not proven to satisfy "
    <> obPredicates ob
    <> case verdict of
      OutOfLimit -> " within the limit of the prover"
      Unproven (Just shown@(_ : _)) -> ": it does not when " <> T.intercalate " and " [n <> " is " <> v | (n, v) <- shown]
      _ -> ""

-- Obligations -------------------------------------------------------------

-- | A crossing into a refined type: where and what it is, what is
-- known there, and the check, as a term; Nothing when the check is not
-- one the prover can state, as that of every element of an array it
-- knows nothing of.
data Obligation = Obligation
  { obSpan :: Span,
    obWhat :: Text,
    obPredicates :: Text,
    -- | How the predicates the crossing is held to are held.
    obHeld :: Refinement,
    obFacts :: [Term],
    obGoal :: Maybe Term,
    -- | A goal that implies it, of a value @reduce@ gives: that the
    -- initial value satisfies the contract, and that the function keeps
    -- it ('induction').
    obInductive :: Maybe Term,
    -- | The goal of each predicate alone, as written, when there are
    -- more than one.
    obParts :: [(Text, Term)],
    -- | The locals in scope, as terms and as they are shown.
    obShown :: [(Term, Text)]
  }

-- | The verdict of a crossing, and, when it is refuted, what is broken
-- and where.
judge :: St -> Obligation -> (Verdict, Refutation)
judge st ob = case obGoal ob of
  Nothing -> plain (Unproven Nothing)
  Just goal ->
    case solve (script Loose [failing]) (map fst shown) of
      Unsat -> plain Proven
      Unknown why
        | weaker [failing] -> plain Proven
        | provenExactly -> plain Proven
        | conjunctsProven -> plain Proven
        | inductive -> plain Proven
        | any (`T.isInfixOf` T.toLower why) ["resource", "canceled", "timeout"] -> plain OutOfLimit
        | otherwise -> plain (Unproven Nothing)
      -- The facts hold together, so the crossing is reached: one that
      -- breaks the goal wherever it is reached is refuted.
      Sat model ->
        case solve (script Loose [goal]) [] of
          Unsat -> refuted model
          _ | weaker [goal] -> refuted model
          _ | provenExactly -> plain Proven
          _ | inductive -> plain Proven
          _ -> plain (Unproven (found model))
    where
      -- Values found loosely may break the goal only in a range of
      -- numbers other than the true one, as a product that is zero
      -- there: then they are looked for exactly, within a smaller
      -- limit (the comment of 'Bounds').
      found model = fmap (filter ((`elem` relevant) . fst)) $ case search [] searchRounds model of
        Just vs -> Just vs
        Nothing
          | vs : _ <-
              [ vs
              | margin <- [scientific 5 (-35), scientific 5 (-34)],
                let told = rounding margin,
                not (null told),
                -- Of numbers short enough to read first: Z3 may
                -- otherwise give ones of hundreds of digits.
                readable <- [legible, []],
                Sat model' <- [solveExactly (script Exact (failing : told <> readable)) (map fst shown)],
                Just vs <- [shownValues told Exact solveExactly model']
              ] ->
              Just vs
        _ -> case solveExactly (script Exact [failing]) (map fst shown) of
          Sat model' -> shownValues [] Exact solveExactly model'
          _ -> Nothing
      -- That a quotient of a divisor not a literal is the exact one
      -- rounded to 34 significant digits, or 0, as it is of a literal
      -- one, times the divisor: |v * y - x| <= 5e-34 * |x|; and first
      -- that it is within a tenth of that, as it is of a quotient whose
      -- leading digit is 9, which is where one rounds to the next
      -- power of ten. Either only guides where values are looked for,
      -- and those found are checked as any are. Products of
      -- unknowns slow Z3 in every proof, so it is told only where
      -- values are looked for, and of the range itself, whose largest
      -- magnitude Z3 then need not choose: of `a / b < 1`, it leads to
      -- a dividend and a divisor so large that the quotient rounds to
      -- 1.
      legible = ["(< " <> magnitudeOf t <> " " <> realLit 1e36 <> ")" | (t, _) <- shown, Just d <- [Map.lookup t (sDecls st)], "() Real)" `T.isSuffixOf` d]
      rounding margin =
        [ "(or (= " <> v <> " 0.0) (<= " <> magnitudeOf ("(- (* " <> v <> " " <> y <> ") " <> x <> ")") <> " (* " <> realLit margin <> " " <> magnitudeOf x <> ")))"
        | (x, y, v, Quotient) <- quotients,
          Nothing <- [rationalValue y]
        ]
      failing = "(not " <> goal <> ")"
      -- A refutation names the predicates that cannot hold where the
      -- crossing is reached, of a contract of more than one, and gives
      -- values at which it is reached, as any would do.
      refuted model =
        ( Refuted,
          ( [p | (p, g) <- obParts ob, solve (script Loose [g]) [] == Unsat || weaker [g]],
            found model
          )
        )
      -- A goal that is a conjunction holds when each of its conjuncts
      -- does: Z3 often decides each of a few string predicates alone
      -- where it gives up on all of them at once.
      inductive = case obInductive ob of
        Just alt -> let f = notT alt in solve (script Loose [f]) [] == Unsat || weaker [f]
        Nothing -> False
      conjunctsProven = case conjuncts goal of
        gs@(_ : _ : _) -> all (\g -> let f = notT g in solve (script Loose [f]) [] == Unsat || weaker [f]) gs
        _ -> False
      -- What holds loosely holds exactly, but not the other way: a sum
      -- of numbers up to 1e20 may be beyond a range that is only above
      -- 1e15. What is neither proven nor refuted loosely is asked again
      -- of the range itself, within the smaller limit, and of the whole
      -- numbers alone: that a square is within the range bounds what is
      -- squared, which Z3 finds of whole numbers only so.
      provenExactly = any ((== Unsat) . (`solveExactly` [])) [script Exact [failing], integral (script Exact [failing])]
      solveExactly = solveLimited exactLimit
      -- Whether assertions cannot hold with what is known, asked of
      -- less than all of it when all of it is not decided: of the
      -- whole numbers alone ("Language.Lask.Prover.Integral"), and of
      -- only the facts that share a value with the goal, those of a
      -- parameter it does not read left out. Each knows less than the
      -- script, so what it cannot hold with, the script cannot either.
      weaker extra =
        any
          ((== Unsat) . (`solve` []))
          ( integral (script Loose extra)
              : [textless extra | any numberText pool]
                <> if length related < length pool then [related' extra, integral (related' extra)] else []
          )
      pool = sAxioms st <> obFacts ob
      -- Of the text of a whole number, its shape alone (a sign and
      -- digits) and not which digits: Z3 decides a pattern of a string
      -- joined from such texts at once without the digits, and often
      -- not at all with them ('interpolated').
      numberText = T.isInfixOf "str.from_int"
      textless extra = T.unlines (boundsOf Loose <> Map.elems (sDecls st) <> ["(assert " <> a <> ")" | a <- filter (not . numberText) pool <> extra])
      related = relatedTo (symbols goal) pool
      -- The locals a value found is shown for: those the goal reads,
      -- and those a fact ties to them. What no fact ties to the goal
      -- can be anything at all, and naming it only misleads.
      relevant =
        let tied = Set.unions (symbols goal : map symbols related)
         in [n | (t, n) <- shown, not (Set.disjoint (symbols t) tied)]
      related' extra = T.unlines (boundsOf Loose <> Map.elems (sDecls st) <> ["(assert " <> a <> ")" | a <- related <> extra])
      -- Values that break the goal, looked for again where those found
      -- do not: Z3 knows only some of what a quotient is, so the
      -- operands it finds may be ones division is exact at, as 1 and 2
      -- of `a / b * b >= 1`. What division gives at them is then told,
      -- which rules them out, and values asked for once more, a few
      -- times at most. What is told is so, so values found with it
      -- are checked as any are.
      search learned k m = case shownValues learned Loose solve m of
        Just vs -> Just vs
        Nothing
          | k > 0,
            not (null quotients),
            Sat at <- solveExactly (script Loose (failing : learned <> pinnedAt m)) operands,
            Just ds <- traverse (dividedAt at) quotients,
            let new = filter (`notElem` learned) (concatMap snd ds),
            not (null new),
            Sat m' <- solveExactly (script Loose (failing : learned <> new)) (map fst shown) ->
              search (learned <> new) (k - 1 :: Int) m'
        _ -> Nothing
      pinnedAt m = ["(= " <> t <> " " <> v <> ")" | (t, _) <- shown, Just v <- [lookup t m]]
      -- The values of a model, made brief, when they break the goal
      -- exactly, with what is learned of the quotients at values found
      -- before.
      shownValues learned bounds ask model =
        let numeric = [t | (t, _) <- shown, Just v <- [lookup t model], Just _ <- [rationalValue v]]
            first = settle learned bounds ask model numeric
            -- Pinning one local can leave another only long values:
            -- when it does, the other order, and none, are tried too.
            -- Each is checked, the briefest first, and the first that
            -- breaks the goal is shown: a long number is shown cut, and
            -- the cut one may not break it.
            others = if any long (map snd first) then [settle learned bounds ask model (reverse numeric), model] else []
            -- Values that break the goal only as a sum or a product
            -- below the least magnitude is 0 are long near any other
            -- number, as `-1` and `-1 - 4e-324`, and short near the
            -- least magnitude, as `5e-324` and `7.5e-324`; they are
            -- looked for there too, of the range itself only.
            small = ["(<= " <> magnitudeOf t <> " (* 1000.0 " <> minNum <> "))" | t <- numeric]
            near = case bounds of
              Exact | not (null others), Sat m <- ask (script bounds (failing : learned <> small)) (map fst shown) -> [settle (learned <> small) bounds ask m numeric]
              _ -> []
            candidates = sortOn (sum . map (shownLength . snd)) (first : others <> near)
         in listToMaybe (mapMaybe (breaksAt learned) candidates)
      -- The values of a model, shown, when they break the goal exactly.
      breaksAt learned model' =
        let told b extra = script b (learned <> extra)
            -- Each value as it is shown, and as it is checked: a number
            -- that does not end is shown cut, and then the cut one is
            -- what is checked.
            given = [(t, n, asShown v r, r) | (t, n) <- shown, Just v <- [lookup t model'], Just r <- [renderValue v]]
            asShown v r = case rationalValue v of
              Just _ | Just c <- readMaybe (T.unpack r) -> realLit c
              _ -> v
            -- The values are shown only when the crossing can be
            -- reached at them, and they break the goal whatever the
            -- prover leaves unknown (a quotient, the text of a
            -- number): otherwise the check may hold at them after all.
            pinned = ["(= " <> t <> " " <> v <> ")" | (t, _, v, _) <- given]
            -- Each quotient is taken to be the one division gives of
            -- the operands a way of reaching the crossing has, and so
            -- is each remainder of a divisor not a literal: left
            -- unknown, a quotient lets the contract of a parameter hold
            -- at values it never holds at, as `b` is 0 for
            -- `floor(b / 2) * 2 != b`, and the goal hold at values it
            -- never holds at. Reached pins the operands too, which only
            -- narrows what is asked, so a way found is one; the goal is
            -- asked of what a quotient is at those operands, which is
            -- so whatever else holds.
            divided = case solveExactly (told Exact pinned) operands of
              Sat m -> traverse (dividedAt m) quotients
              _ -> Nothing
            reached = maybe False (\ds -> isSat solveExactly (told Exact (pinned <> concatMap fst ds))) divided
            breaks = case divided of
              Just ds | reached -> case solveExactly (told Exact (goal : pinned <> concatMap snd ds)) [] of
                Unsat -> True
                _ -> False
              _ -> False
         in if breaks then Just [(n, brief r) | (_, n, _, r) <- given] else Nothing
      magnitudeOf t = "(ite (< " <> t <> " 0.0) (- " <> t <> ") " <> t <> ")"
      brief v = if "\"" `T.isPrefixOf` v then v else briefNumber v
      shownLength v = maybe 0 T.length (renderValue v)
      long v = shownLength v > 40
      -- Each number that is long to read is pinned, one local after the
      -- other, to the first shorter one under which the goal still
      -- fails, if any; then the values the pins leave.
      settle learned bounds ask fallback order =
        let pins = foldl (pin learned bounds ask) [] order
         in case ask (script bounds (failing : learned <> pins)) (map fst shown) of
              Sat m -> m
              _ -> fallback
      pin learned bounds ask pins t = case ask (script bounds (failing : learned <> pins)) [t] of
        Sat [(_, v)]
          | Just r <- rationalValue v,
            p : _ <- [p | c <- simpler r, let p = "(= " <> t <> " " <> realLit c <> ")", isSat ask (script bounds (failing : learned <> pins <> [p]))] ->
              pins <> [p]
        _ -> pins
      isSat ask sc = case ask sc [] of
        Sat _ -> True
        _ -> False
  where
    script bounds extra =
      T.unlines $
        boundsOf bounds
          <> Map.elems (sDecls st)
          <> ["(assert " <> a <> ")" | a <- sAxioms st <> obFacts ob <> extra]
    -- Only the locals the question is about: those its facts and its
    -- goal name, and those the axioms tie to them.
    asked = reach (symbols (T.concat (obFacts ob <> maybe [] pure (obGoal ob))))
    reach known =
      let more = Set.unions [ss | a <- sAxioms st, let ss = symbols a, not (Set.disjoint ss known)]
          known' = Set.union known more
       in if known' == known then known else reach known'
    shown = [(t, n) | (t, n) <- nub (obShown ob), t `Set.member` asked]
    quotients = [q | q@(x, y, v, _) <- sQuotients st, not (Set.disjoint (symbols (x <> y <> v)) asked)]
    operands = concat [[x, y] | (x, y, _, _) <- quotients]
    -- A quotient and its operands as the model of a way of reaching
    -- the crossing has them, and that the quotient is so at those
    -- operands; nothing of a quotient whose divisor is zero there,
    -- which that way does not compute.
    dividedAt m (x, y, v, how) = do
      a <- numberAt m x
      b <- numberAt m y
      if b == 0
        then pure ([], [])
        else do
          q <- case how of
            Quotient -> fitNumber (quotient a b)
            Remainder -> Just (remainder a b)
          let at = ["(= " <> x <> " " <> realLit a <> ")", "(= " <> y <> " " <> realLit b <> ")"]
              is = "(= " <> v <> " " <> realLit q <> ")"
          pure (at <> [is], ["(=> (and " <> T.unwords at <> ") " <> is <> ")"])
    numberAt m t = decimalValue =<< lookup t m

-- | The resource limit of a query with the exact range of a Number,
-- which looks only for values to show: a tenth of the limit of the
-- others, since its steps can be far slower (the comment of 'Bounds').
exactLimit :: Int
exactLimit = resourceLimit `div` 10

-- | How many times values that break a goal are looked for again, when
-- those found break it only by what Z3 leaves unknown of a quotient.
searchRounds :: Int
searchRounds = 8

-- | The assertions that share a symbol with those given, or with one
-- that does, and so on.
relatedTo :: Set.Set Text -> [Term] -> [Term]
relatedTo known0 pool = [a | (a, ss) <- withSymbols, not (Set.disjoint ss closure)]
  where
    withSymbols = [(a, symbols a) | a <- pool]
    closure = grow known0
    grow known =
      let known' = Set.unions (known : [ss | (_, ss) <- withSymbols, not (Set.disjoint ss known)])
       in if Set.size known' == Set.size known then known else grow known'

-- | The quoted symbols of a term.
symbols :: Term -> Set.Set Text
symbols t = Set.fromList ["|" <> x <> "|" | (i, x) <- zip [0 :: Int ..] (T.splitOn "|" t), odd i]

-- Symbolic values ---------------------------------------------------------

type Term = Text

-- | What the prover knows of a value: a term of its sort, or, for a
-- value whose sort is not yet known, a name its terms are made from
-- once it is used at one.
data Sym
  = SNum Term
  | SStr Term
  | SBool Term
  | -- | An array: its size, an @Int@, and its elements when it is
    -- written out.
    SArr Term (Maybe [Sym])
  | SRec [(Text, Sym)]
  | SNull
  | SVar Text
  | -- | A value that is one of several, each under its guard: the
    -- branches of a conditional. The guards exclude each other and
    -- cover every case. What is computed of such a value is computed
    -- of each, so that Z3 sees no conditional inside arithmetic, which
    -- it decides far worse (@floor@ of one, above all).
    SCases [(Term, Sym)]

-- | The alternatives of a value, each under its guard.
alternatives :: Sym -> [(Term, Sym)]
alternatives s = case s of
  SCases cs -> cs
  _ -> [("true", s)]

-- | A value of alternatives, nested ones flattened.
cases :: [(Term, Sym)] -> Sym
cases cs = case [(conj [g, g'], s') | (g, s) <- cs, (g', s') <- alternatives s] of
  [("true", s)] -> s
  flat -> SCases flat

-- | Compute of each alternative of a value. The result of each is
-- under its guard, and so is the condition under which it does not
-- fail.
each :: Sym -> (Sym -> M (Term, Sym)) -> M (Term, Sym)
each s f = case s of
  SCases cs -> do
    rs <- forM cs $ \(g, x) -> (,) g <$> f x
    pure (conj [implies g d | (g, (d, _)) <- rs], cases [(g, v) | (g, (_, v)) <- rs])
  _ -> f s

-- | Compute of each pair of alternatives of two values, while there are
-- few enough of them.
each2 :: Sym -> Sym -> (Sym -> Sym -> M (Term, Sym)) -> M (Term, Sym)
each2 a b f
  | length (alternatives a) * length (alternatives b) > 16 = f a b
  | otherwise = each a (\x -> each b (f x))

data Env = Env
  { eLocals :: Map Text Sym,
    -- | The predicates a goal is made of: those held so, or all.
    eHeld :: Maybe Refinement,
    -- | What holds wherever the expression is evaluated.
    ePath :: [Term],
    -- | The locals as they are shown, innermost first.
    eShown :: [(Text, Sym)],
    -- | The one predicate, as written, a goal is made of, when not all.
    eOnly :: Maybe Text
  }

emptyEnv :: Env
emptyEnv = Env Map.empty Nothing [] [] Nothing

data St = St
  { sCore :: CoreProgram,
    sDecls :: Map Text Text,
    sAxioms :: [Term],
    sNext :: Int,
    sObligations :: [Obligation],
    -- | The predicate of each pattern read inexactly, by the built-in
    -- that matches it.
    sRegex :: Map (Text, Text) Text,
    -- | The contracts each value of unknown sort is known to satisfy.
    sKnown :: Map Text [Contract],
    -- | The top-level values met, and those being met.
    sTops :: Map (FilePath, Text) (Term, Sym),
    -- | Each arithmetic result: when it is below the least magnitude,
    -- and the exact result it is otherwise.
    sFlushed :: Map Term (Term, Term),
    -- | Each quotient, and each remainder of a divisor that is not a
    -- literal, as its dividend, divisor, term and what it is: the
    -- prover knows little of it, and a counterexample is checked
    -- against what it is.
    sQuotients :: [(Term, Term, Term, Divided)],
    -- | The arrays an iteration builds, by their size: an element of
    -- one, under the condition that it is one.
    sElements :: Map Term (Term, Sym),
    -- | The arrays @range@ builds, by their size: the integers from the
    -- first bound up to the second.
    sRanges :: Map Term (Term, Term),
    -- | The arrays made of the elements of others, by their size: those
    -- others, every element of which is one of theirs.
    sParts :: Map Term [Sym],
    -- | The joins met, by the array and the separator: the same join of
    -- the same array is the same string.
    sJoins :: Map (Term, Term) Term,
    -- | The values @reduce@ gives, by their term: how they are made.
    sReduces :: Map Term Reduction
  }

-- | A @reduce@: where it is, the initial value, what is known of every
-- element, the bounds of a range reduced, and the function.
data Reduction = Reduction Env Sym (Maybe Contract) (Maybe (Term, Term)) Lam

-- | What a term the prover leaves unknown divides to.
data Divided = Quotient | Remainder

initial :: CoreProgram -> St
initial core = St core Map.empty [] 0 [] Map.empty Map.empty Map.empty Map.empty [] Map.empty Map.empty Map.empty Map.empty Map.empty

type M = State St

declare :: Text -> Text -> M ()
declare name line = modify (\s -> s {sDecls = Map.insert name line (sDecls s)})

axiom :: Term -> M ()
axiom t = modify (\s -> s {sAxioms = sAxioms s <> [t]})

freshName :: Text -> M Text
freshName hint = do
  n <- gets sNext
  modify (\s -> s {sNext = n + 1})
  pure (hint <> "#" <> T.pack (show n))

-- | A symbol, quoted, of a name and a sort's suffix.
sym :: Text -> Text -> Term
sym name suffix = "|" <> T.filter (/= '|') name <> "!" <> suffix <> "|"

-- | The number a name stands for: a real within the range of Number
-- (4.1), and either zero or not below the least magnitude.
numVar :: Text -> M Term
numVar name = do
  let v = sym name "n"
  known <- gets (Map.member v . sDecls)
  if known
    then pure v
    else do
      declare v ("(declare-fun " <> v <> " () Real)")
      axiom (inDomain v)
      pure v

strVar :: Text -> M Term
strVar name = do
  let v = sym name "s"
  declare v ("(declare-fun " <> v <> " () String)")
  pure v

boolVar :: Text -> M Term
boolVar name = do
  let v = sym name "b"
  declare v ("(declare-fun " <> v <> " () Bool)")
  pure v

sizeVar :: Text -> M Term
sizeVar name = do
  let v = sym name "len"
  known <- gets (Map.member v . sDecls)
  if known
    then pure v
    else do
      declare v ("(declare-fun " <> v <> " () Int)")
      axiom ("(and (>= " <> v <> " 0) (< " <> v <> " " <> countBound <> "))")
      pure v

-- | A value about which nothing is known but its type.
freshOf :: Text -> Type -> M Sym
freshOf hint t = do
  name <- freshName hint
  symOf name t

-- | The symbolic value a name stands for, by its type.
symOf :: Text -> Type -> M Sym
symOf name t = case t of
  TyNumber -> SNum <$> numVar name
  TyString -> SStr <$> strVar name
  TyBool -> SBool <$> boolVar name
  TyArray _ -> (`SArr` Nothing) <$> sizeVar name
  TyNull -> pure SNull
  -- A record's fields, each a value of its own; a field that may be
  -- absent is one the prover knows nothing of.
  TyRecord fs ->
    SRec
      <$> sequence
        [ (,) f <$> if fieldOptional fd then pure (SVar (name <> "." <> f)) else symOf (name <> "." <> f) (fieldType fd)
        | (f, fd) <- Map.toList fs
        ]
  _ -> pure (SVar name)

fresh :: M Sym
fresh = SVar <$> freshName "_"

asNum :: Sym -> M (Maybe Term)
asNum s = case s of
  SNum t -> pure (Just t)
  SCases cs -> collapse asNum cs
  SVar k -> Just <$> numVar k
  _ -> pure Nothing

asStr :: Sym -> M (Maybe Term)
asStr s = case s of
  SStr t -> pure (Just t)
  SCases cs -> collapse asStr cs
  SVar k -> Just <$> strVar k
  _ -> pure Nothing

asBool :: Sym -> M (Maybe Term)
asBool s = case s of
  SBool t -> pure (Just t)
  SCases cs -> collapse asBool cs
  SVar k -> Just <$> boolVar k
  _ -> pure Nothing

asSize :: Sym -> M (Maybe Term)
asSize s = case s of
  SArr n _ -> pure (Just n)
  SCases cs -> collapse asSize cs
  SVar k -> Just <$> sizeVar ("size of " <> k)
  _ -> pure Nothing

-- | The term of a value of alternatives: a conditional, when each is of
-- the sort.
collapse :: (Sym -> M (Maybe Term)) -> [(Term, Sym)] -> M (Maybe Term)
collapse as' cs = do
  ts <- mapM (as' . snd) cs
  pure $ case reverse (zip (map fst cs) ts) of
    (_, Just lastT) : rest -> foldl (\acc (g, t) -> ite g <$> t <*> acc) (Just lastT) rest
    _ -> Nothing

-- | A boolean, made up when the value is not one the prover knows.
boolOf :: Sym -> M Term
boolOf s = asBool s >>= maybe (boolVar =<< freshName "_") pure

-- Terms -------------------------------------------------------------------

conj :: [Term] -> Term
conj ts = case filter (/= "true") ts of
  [] -> "true"
  [t] -> t
  ts' -> "(and " <> T.unwords ts' <> ")"

implies :: Term -> Term -> Term
implies a b
  | b == "true" = "true"
  | a == "true" = b
  | otherwise = "(=> " <> a <> " " <> b <> ")"

notT :: Term -> Term
notT t = "(not " <> t <> ")"

ite :: Term -> Term -> Term -> Term
ite c a b = "(ite " <> c <> " " <> a <> " " <> b <> ")"

-- | The largest magnitude of a Number, and the least nonzero one (4.1),
-- as constants that a script states ('Bounds').
maxNum, minNum :: Term
maxNum = "num.max"
minNum = "num.tiny"

-- | How a script states the range of a Number. Exactly, Z3 works with
-- numbers of hundreds of digits, and one step of its work, which the
-- resource limit counts, can take a thousand times as long as another:
-- a query of a floor of a product took minutes within the limit. Loose,
-- it is known only that the largest magnitude is above @1e15@ and the
-- least below @1e-15@, which the true ones are: what holds of every
-- range of those holds of the true one, so that a proof or a refutation
-- made loosely stands, values that break a goal loosely are shown
-- only when they break it exactly, and a goal neither proven nor
-- refuted loosely is asked exactly, within a smaller limit.
data Bounds = Loose | Exact

boundsOf :: Bounds -> [Term]
boundsOf b =
  ["(declare-fun " <> maxNum <> " () Real)", "(declare-fun " <> minNum <> " () Real)"]
    <> case b of
      Exact ->
        [ "(assert (= " <> maxNum <> " " <> realLit 1.7976931348623157e308 <> "))",
          "(assert (= " <> minNum <> " " <> realLit (scientific 5 (-324)) <> "))"
        ]
      Loose ->
        [ "(assert (> " <> maxNum <> " " <> realLit 1e15 <> "))",
          "(assert (and (> " <> minNum <> " 0.0) (< " <> minNum <> " " <> realLit 1e-15 <> ")))"
        ]

inDomain :: Term -> Term
inDomain v =
  conj
    [ "(<= " <> v <> " " <> maxNum <> ")",
      "(>= " <> v <> " (- " <> maxNum <> "))",
      "(or (= " <> v <> " 0.0) (>= " <> v <> " " <> minNum <> ") (<= " <> v <> " (- " <> minNum <> ")))"
    ]

inRange :: Term -> Term
inRange v = conj ["(<= " <> v <> " " <> maxNum <> ")", "(>= " <> v <> " (- " <> maxNum <> "))"]

-- | An arithmetic result: a number beyond the range fails, and one below
-- the least magnitude is zero (4.1). Names stand for the exact result
-- and the number, so that terms do not grow with each operation.
arith :: Term -> M (Term, Term)
arith exact = do
  name <- freshName "_"
  let raw = sym name "raw"
      v = sym name "n"
  declare raw ("(declare-fun " <> raw <> " () Real)")
  declare v ("(declare-fun " <> v <> " () Real)")
  axiom ("(= " <> raw <> " " <> exact <> ")")
  let tiny = "(and (< " <> raw <> " " <> minNum <> ") (> " <> raw <> " (- " <> minNum <> ")))"
  axiom ("(= " <> v <> " (ite " <> tiny <> " 0.0 " <> raw <> "))")
  modify (\s -> s {sFlushed = Map.insert v (tiny, raw) (sFlushed s)})
  pure (inRange raw, v)

-- | The floor of a number. Of an arithmetic result, it is taken of the
-- exact result, under the condition that it is not zeroed, since Z3
-- decides a floor of a conditional far worse than a conditional of
-- floors.
floorOf :: Term -> M Term
floorOf t = do
  flushed <- gets (Map.lookup t . sFlushed)
  named $ case flushed of
    Just (tiny, raw) -> "(ite " <> tiny <> " 0.0 (to_real (to_int " <> raw <> ")))"
    Nothing -> "(to_real (to_int " <> t <> "))"

-- | A number a term computes that does not fail, named.
named :: Term -> M Term
named t = do
  name <- freshName "_"
  let v = sym name "n"
  declare v ("(declare-fun " <> v <> " () Real)")
  axiom ("(= " <> v <> " " <> t <> ")")
  pure v

-- | The largest character Z3's strings hold.
maxChar :: Char
maxChar = toEnum 0x2FFFF

-- Translation -------------------------------------------------------------

-- | What evaluating an expression gives where an environment holds:
-- the condition under which it does not fail, and its value.
tr :: Env -> Core -> M (Term, Sym)
tr env c = case coreF c of
  CNull -> pure ("true", SNull)
  CBool b -> pure ("true", SBool (if b then "true" else "false"))
  CNumber n -> pure ("true", SNum (realLit n))
  CStrLit s
    | T.all (<= maxChar) s -> pure ("true", SStr (strLit s))
    | otherwise -> (,) "true" . SStr <$> (strVar =<< freshName "_")
  CStr ps -> do
    rs <- mapM (interpolated env) ps
    pure
      ( conj (map fst rs),
        SStr $ case map snd rs of
          [] -> "\"\""
          [t] -> t
          ts -> "(str.++ " <> T.unwords ts <> ")"
      )
  CVar (LocalRef x) -> case Map.lookup x (eLocals env) of
    Just s -> pure ("true", s)
    Nothing -> (,) "true" <$> fresh
  CVar (TopRef p n) -> topValue p n
  CArray es -> do
    rs <- mapM (tr env) es
    pure (conj (map fst rs), SArr (T.pack (show (length es))) (Just (map snd rs)))
  CRecordLit fs -> do
    rs <- mapM (tr env . snd) fs
    pure (conj (map fst rs), SRec (zip (map fst fs) (map snd rs)))
  CDot r f -> do
    (d, s) <- tr env r
    case s of
      SRec fs | Just v <- lookup f fs -> pure (d, v)
      SVar k -> pure (d, SVar (k <> "." <> f))
      _ -> (,) d <$> fresh
  CIf cond t e -> do
    (dc, sc) <- tr env cond
    b <- boolOf sc
    (dt, st) <- tr (assume [dc, b] env) t
    (de, se) <- tr (assume [dc, notT b] env) e
    v <- merge b st se
    pure (conj [dc, ite b dt de], v)
  CAnd a b -> do
    (da, sa) <- tr env a
    ba <- boolOf sa
    (db, sb) <- tr (assume [da, ba] env) b
    bb <- boolOf sb
    pure (conj [da, implies ba db], SBool ("(and " <> ba <> " " <> bb <> ")"))
  COr a b -> do
    (da, sa) <- tr env a
    ba <- boolOf sa
    (db, sb) <- tr (assume [da, notT ba] env) b
    bb <- boolOf sb
    pure (conj [da, implies (notT ba) db], SBool ("(or " <> ba <> " " <> bb <> ")"))
  CNot a -> do
    (d, s) <- tr env a
    b <- boolOf s
    pure (d, SBool (notT b))
  CBin op a b -> do
    (da, sa) <- tr env a
    (db, sb) <- tr env b
    (d, v) <- binary op sa sb
    pure (conj [da, db, d], v)
  CDo stmts -> block env stmts
  CCheck v k what -> do
    (d, s) <- tr env v
    goal <- contractGoal env s k
    -- Each part of an array or a record literal is its own crossing,
    -- named as the check at run time names it.
    forM_ (crossingParts v s k) $ \(path, x, pk) ->
      obligation env (coreSpan v) (what <> pathText path) pk (d : ePath env) x (\f -> contractGoal (f env) x pk)
    know s k
    pure (conj [d, fromMaybe "true" goal], s)
  CHolds v k -> do
    (d, s) <- tr env v
    goal <- contractGoal env s k
    maybe ((,) d <$> fresh) (\g -> pure (d, SBool g)) goal
  CLam lam -> do
    lambda env Nothing [] lam
    (,) "true" <$> fresh
  -- A cast to a number, a string or a boolean gives the value as it is
  -- when it does not fail (15.8): so does the narrowing of a case arm.
  CCast v t
    | t `elem` [TyNumber, TyString, TyBool] -> tr env v
    -- A cast to any other type gives a value of that type, of which
    -- nothing else is known: one made from the type, so that a record's
    -- fields are values of their own, and the contract the cast is
    -- checked against is then known of them.
    | otherwise -> do
        (d, _) <- tr env v
        (,) d <$> freshOf "cast" t
  CIndex IdxArray xs i -> do
    (dx, sx) <- tr env xs
    (di, _) <- tr env i
    v <- fresh
    -- Known where the element is taken, as of an array that has it.
    f <- elementOf sx >>= maybe (pure Nothing) (factOf env v)
    pure (conj [dx, di, fromMaybe "true" f], v)
  CIndex IdxMap m i -> do
    (dm, sm) <- tr env m
    (di, _) <- tr env i
    v <- fresh
    f <- valueOf sm >>= maybe (pure Nothing) (factOf env v)
    pure (conj [dm, di, fromMaybe "true" f], v)
  CApp (Core _ (CVar (BuiltinRef b))) pos [] -> builtin env b pos
  CApp (Core _ (CVar (TopRef p n))) pos kws -> call env (coreSpan c) p n pos kws
  _ -> do
    mapM_ (tr env) (coreChildren c)
    (,) "true" <$> fresh

assume :: [Term] -> Env -> Env
assume ts env = env {ePath = ePath env <> filter (/= "true") ts}

-- | The value of a branch: one term when both branches are of the
-- same sort.
merge :: Term -> Sym -> Sym -> M Sym
merge b x y = pure (cases [(b, x), (notT b, y)])

binary :: PrimOp -> Sym -> Sym -> M (Term, Sym)
binary op a0 b0 = each2 a0 b0 (binary1 op)

-- | Whether a whole number has no prime factor but 2 and 5.
onlyTwosAndFives :: Integer -> Bool
onlyTwosAndFives n
  | n == 1 = True
  | n `mod` 2 == 0 = onlyTwosAndFives (n `div` 2)
  | n `mod` 5 == 0 = onlyTwosAndFives (n `div` 5)
  | otherwise = False

binary1 :: PrimOp -> Sym -> Sym -> M (Term, Sym)
binary1 op a b = case op of
  PAdd -> numeric "+"
  PSub -> numeric "-"
  PMul -> numeric "*"
  PDiv -> do
    na <- asNum a
    nb <- asNum b
    case (na, nb) of
      -- A literal divisor whose digits are a product of twos and fives
      -- divides every number to a decimal that ends, which is the
      -- quotient itself (6.2).
      (Just x, Just y)
        | Just c <- rationalValue y,
          c /= 0,
          onlyTwosAndFives (abs (numerator c)) -> do
            (d, v) <- arith ("(/ " <> x <> " " <> y <> ")")
            pure (conj ["(not (= " <> y <> " 0.0))", d], SNum v)
      (Just x, Just y) -> do
        declare "ldiv" "(declare-fun ldiv (Real Real) Real)"
        v <- named ("(ldiv " <> x <> " " <> y <> ")")
        modify (\s -> s {sQuotients = sQuotients s <> [(x, y, v, Quotient)]})
        -- Rounding keeps the sign of the quotient, or makes it 0.
        axiom ("(=> (or (and (>= " <> x <> " 0.0) (> " <> y <> " 0.0)) (and (<= " <> x <> " 0.0) (< " <> y <> " 0.0))) (>= " <> v <> " 0.0))")
        axiom ("(=> (or (and (<= " <> x <> " 0.0) (> " <> y <> " 0.0)) (and (>= " <> x <> " 0.0) (< " <> y <> " 0.0))) (<= " <> v <> " 0.0))")
        -- Rounding is monotone, and 1 is a number it keeps: a quotient
        -- of a dividend no larger than the divisor is no larger than 1,
        -- and of one no smaller, no smaller than 1, in magnitude.
        let mag t = "(ite (< " <> t <> " 0.0) (- " <> t <> ") " <> t <> ")"
        axiom ("(=> (<= " <> mag x <> " " <> mag y <> ") (<= " <> mag v <> " 1.0))")
        axiom ("(=> (and (>= " <> mag x <> " " <> mag y <> ") (not (= " <> y <> " 0.0))) (>= " <> mag v <> " 1.0))")
        axiom ("(=> (= " <> x <> " 0.0) (= " <> v <> " 0.0))")
        -- Of a literal divisor the quotient is the exact one rounded to
        -- 34 significant digits, unless it is too small and so 0.
        case rationalValue y of
          Just c | c /= 0 -> do
            let exact = "(/ " <> x <> " " <> y <> ")"
                off = "(- " <> v <> " " <> exact <> ")"
                size = "(ite (< " <> exact <> " 0.0) (- " <> exact <> ") " <> exact <> ")"
                bound = "(* " <> realLit (scientific 5 (-34)) <> " " <> size <> ")"
            axiom ("(or (= " <> v <> " 0.0) (and (<= " <> off <> " " <> bound <> ") (>= " <> off <> " (- " <> bound <> "))))")
          _ -> pure ()
        pure ("(not (= " <> y <> " 0.0))", SNum v)
      _ -> (,) "true" . SNum <$> (numVar =<< freshName "_")
  PEq -> (,) "true" <$> (SBool <$> equal a b)
  PNe -> (,) "true" <$> (SBool . notT <$> equal a b)
  PLt -> order "<"
  PLe -> order "<="
  PGt -> order ">"
  PGe -> order ">="
  where
    numeric f = do
      na <- asNum a
      nb <- asNum b
      case (na, nb) of
        (Just x, Just y) -> do
          (d, v) <- arith ("(" <> f <> " " <> x <> " " <> y <> ")")
          -- Whole numbers give a whole number, which Z3 does not find
          -- through to_int by itself.
          axiom ("(=> (and (is_int " <> x <> ") (is_int " <> y <> ")) (is_int " <> v <> "))")
          pure (d, SNum v)
        _ -> (,) "true" . SNum <$> (numVar =<< freshName "_")
    -- Only numbers are ordered here: the order of strings is left
    -- unknown.
    order f = case (a, b) of
      (SStr _, _) -> unknownBool
      (_, SStr _) -> unknownBool
      _ -> do
        na <- asNum a
        nb <- asNum b
        case (na, nb) of
          (Just x, Just y) -> pure ("true", SBool ("(" <> f <> " " <> x <> " " <> y <> ")"))
          _ -> unknownBool
    unknownBool = (,) "true" . SBool <$> (boolVar =<< freshName "_")

-- | Whether two values are equal, as @==@ compares them.
equal :: Sym -> Sym -> M Term
equal a0 b0 = case (a0, b0) of
  (SCases _, _) -> split
  (_, SCases _) -> split
  _ -> equal1 a0 b0
  where
    split = do
      (_, v) <- each2 a0 b0 (\x y -> (,) "true" . SBool <$> equal1 x y)
      boolOf v

equal1 :: Sym -> Sym -> M Term
equal1 a b = case (a, b) of
  (SNum x, _) -> with asNum x b
  (_, SNum y) -> with asNum y a
  (SStr x, _) -> with asStr x b
  (_, SStr y) -> with asStr y a
  (SBool x, _) -> with asBool x b
  (_, SBool y) -> with asBool y a
  (SNull, SNull) -> pure "true"
  -- Values of too many cases to compare case by case (each2): each is
  -- one term when its cases are all of one sort.
  _ -> same [asNum, asStr, asBool]
  where
    same [] = boolVar =<< freshName "_"
    same (as' : rest) = do
      x <- as' a
      y <- as' b
      case (x, y) of
        (Just t, Just u) -> pure ("(= " <> t <> " " <> u <> ")")
        _ -> same rest
    with as' x other = do
      o <- as' other
      case (o, other) of
        (Just y, _) -> pure ("(= " <> x <> " " <> y <> ")")
        (Nothing, SNull) -> pure "false"
        _ -> boolVar =<< freshName "_"

-- | A call of a built-in: those of the predicate fragment computed, and
-- every other one a value about which nothing is known.
builtin :: Env -> Text -> [Core] -> M (Term, Sym)
builtin env b args = do
  (rs, iterated) <- case args of
    -- The function given an iteration over an array is called with its
    -- elements: one whose elements satisfy a contract gives them it.
    [xs, Core _ (CLam lam)]
      | b `elem` ["map", "filter", "for_each", "sort_by", "find", "any", "flat_map"] -> do
          (dx, sx) <- tr env xs
          k <- elementOf sx
          bounds <- rangeOf sx
          (given, ps, (db, r)) <- lambdaOf' env Nothing [k] (fmap between bounds) lam
          v <- case (b, sx, ps) of
            -- An array as long as the one iterated, of the results of
            -- the function, or one no longer, of the elements for
            -- which it is true.
            ("map", SArr n _, _) -> built "(=" n (conj [given, db]) r
            ("filter", SArr n _, p : _) -> do
              holds <- asBool r
              built "(<=" n (conj [given, db, fromMaybe "false" holds]) p
            ("sort_by", SArr n _, p : _) -> built "(=" n given p
            _ -> fresh
          pure ([(dx, sx), ("true", v)], case v of SArr {} -> Just v; _ -> Nothing)
    [xs, z, Core _ (CLam lam)]
      | b == "reduce" -> do
          (dx, sx) <- tr env xs
          rz <- tr env z
          k <- elementOf sx
          bounds <- rangeOf sx
          () <$ lambdaOf'' env Nothing [Nothing, k] [PNone, maybe PNone (PNumber . between) bounds] lam
          -- A value of the sort of the initial one, of which what is
          -- known is proven by induction ('induction').
          v <- like (snd rz)
          case v of
            SNum t -> modify (\st -> st {sReduces = Map.insert t (Reduction env (snd rz) k bounds lam) (sReduces st)})
            SStr t -> modify (\st -> st {sReduces = Map.insert t (Reduction env (snd rz) k bounds lam) (sReduces st)})
            _ -> pure ()
          pure ([(dx, sx), rz, ("true", v)], Just v)
    _ -> (\r -> (r, Nothing)) <$> mapM (tr env) args
  let d = conj (map fst rs)
      vs = map snd rs
  case (b, vs) of
    _ | Just v <- iterated -> pure (d, v)
    -- It never returns: what comes after it is reached only when it is
    -- not evaluated.
    ("fail", _) -> pure ("false", SNull)
    ("add", [x, y]) -> withArgs d (binary PAdd x y)
    ("sub", [x, y]) -> withArgs d (binary PSub x y)
    ("mul", [x, y]) -> withArgs d (binary PMul x y)
    ("div", [x, y]) -> withArgs d (binary PDiv x y)
    -- The integers from one bound up to the other: it fails of any
    -- other number.
    ("range", [x, y]) -> do
      bs <- (,) <$> asNum x <*> asNum y
      case bs of
        (Just lo, Just hi) -> do
          m <- sizeVar =<< freshName "_"
          let whole = "(and (is_int " <> lo <> ") (is_int " <> hi <> "))"
          axiom ("(=> " <> whole <> " (= (to_real " <> m <> ") (ite (<= " <> hi <> " " <> lo <> ") 0.0 (- " <> hi <> " " <> lo <> "))))")
          e <- numVar =<< freshName "_"
          modify (\st -> st {sRanges = Map.insert m (lo, hi) (sRanges st), sElements = Map.insert m (between (lo, hi) e, SNum e) (sElements st)})
          pure (conj [d, whole], SArr m Nothing)
        _ -> (,) d <$> fresh
    -- Arrays of the elements of another: their size, and what is known
    -- of every element of it.
    ("join", [xs, sep]) -> do
      my <- asStr sep
      case (xs, my) of
        -- The elements written out, and the separator between them.
        (SArr _ (Just es), Just y) -> do
          mes <- mapM asStr es
          case sequence mes of
            Just ts -> pure (d, SStr (joined (intersperse y ts)))
            Nothing -> (,) d <$> fresh
        (SArr n _, Just y) -> do
          met <- gets (Map.lookup (n, y) . sJoins)
          case met of
            Just v -> pure (d, SStr v)
            Nothing -> do
              v <- strVar =<< freshName "_"
              modify (\st -> st {sJoins = Map.insert (n, y) v (sJoins st)})
              axiom ("(=> (= " <> n <> " 0) (= " <> v <> " \"\"))")
              -- A line break of the join is one of an element or of the
              -- separator: of an element, one that satisfies what every
              -- element is known to, a witness of its own.
              k <- elementOf xs
              forM_ ["\n", "\r"] $ \c -> do
                some <- boolVar =<< freshName "_"
                case k of
                  Just ek -> do
                    w <- freshOf "element" TyString
                    fact <- factOf env w ek
                    case w of
                      SStr wt -> axiom ("(=> " <> some <> " (and " <> fromMaybe "true" fact <> " " <> lineIn wt c <> "))")
                      _ -> pure ()
                  Nothing -> pure ()
                axiom ("(=> " <> lineIn v c <> " (or " <> some <> " " <> lineIn y c <> "))")
              pure (d, SStr v)
        _ -> (,) d <$> fresh
    ("reverse", [xs]) -> (,) d <$> partOf [xs] (\ns m -> "(= " <> m <> " " <> T.concat ns <> ")")
    ("take", [xs, k]) -> withArgs d $ numeric1 k $ \t -> (,) "true" <$> partOf [xs] (\ns m -> sliceSize ns m "0.0" t)
    ("drop", [xs, k]) -> withArgs d $ numeric1 k $ \t -> (,) "true" <$> partOf [xs] (\ns m -> sliceSize ns m t ("(to_real " <> T.concat ns <> ")"))
    ("slice", [xs, a, z]) -> withArgs d $ numeric2 a z $ \t u -> (,) "true" <$> partOf [xs] (\ns m -> sliceSize ns m t u)
    ("concat_array", [xs, ys]) -> (,) d <$> partOf [xs, ys] (\ns m -> "(= " <> m <> " (+ " <> T.unwords ns <> "))")
    ("abs", [x]) -> withArgs d $ each x $ \y -> numeric1 y $ \t -> pure ("true", cases [("(< " <> t <> " 0.0)", SNum ("(- " <> t <> ")")), ("(>= " <> t <> " 0.0)", SNum t)])
    ("ceil", [x]) -> withArgs d $ each x $ \y -> numeric1 y $ \t -> (,) "true" . SNum <$> named ("(- (to_real (to_int (- " <> t <> "))))")
    ("min", [x, y]) -> withArgs d $ each2 x y $ \x' y' -> numeric2 x' y' $ \t u -> pure ("true", cases [("(<= " <> t <> " " <> u <> ")", SNum t), ("(> " <> t <> " " <> u <> ")", SNum u)])
    ("max", [x, y]) -> withArgs d $ each2 x y $ \x' y' -> numeric2 x' y' $ \t u -> pure ("true", cases [("(>= " <> t <> " " <> u <> ")", SNum t), ("(< " <> t <> " " <> u <> ")", SNum u)])
    -- The remainder of a division rounded down (15.2): 0 or of the
    -- sign of the divisor, below it in magnitude, and whole of whole
    -- numbers. Of a constant divisor it is also the exact remainder;
    -- of an unknown one that would be a non-linear question, which
    -- these bounds spare Z3.
    ("mod", [x, y]) -> withArgs d $ each2 x y $ \x' y' -> numeric2 x' y' $ \t u -> do
      v <- if constant u
        then snd <$> arith ("(- " <> t <> " (* " <> u <> " (to_real (to_int (/ " <> t <> " " <> u <> ")))))")
        else do
          r <- numVar =<< freshName "_"
          modify (\s -> s {sQuotients = sQuotients s <> [(t, u, r, Remainder)]})
          pure r
      axiom ("(=> (> " <> u <> " 0.0) (and (>= " <> v <> " 0.0) (< " <> v <> " " <> u <> ")))")
      axiom ("(=> (< " <> u <> " 0.0) (and (<= " <> v <> " 0.0) (> " <> v <> " " <> u <> ")))")
      axiom ("(=> (and (is_int " <> t <> ") (is_int " <> u <> ")) (is_int " <> v <> "))")
      pure ("(not (= " <> u <> " 0.0))", SNum v)
    ("clamp", [x, lo, hi]) -> do
      ns <- mapM asNum [x, lo, hi]
      case ns of
        [Just t, Just l, Just h] ->
          withArgs d . pure $
            ( "(<= " <> l <> " " <> h <> ")",
              cases
                [ ("(< " <> t <> " " <> l <> ")", SNum l),
                  ("(and (>= " <> t <> " " <> l <> ") (> " <> t <> " " <> h <> "))", SNum h),
                  ("(and (>= " <> t <> " " <> l <> ") (<= " <> t <> " " <> h <> "))", SNum t)
                ]
            )
        _ -> (,) d <$> fresh
    _ -> (,) d <$> fragment vs
  where
    withArgs d act = do
      (d', v) <- act
      pure (conj [d, d'], v)
    numeric1 x f = asNum x >>= maybe ((,) "true" <$> fresh) f
    constant t = T.all (`elem` ("0123456789.()-/ " :: String)) t
    numeric2 x y f = do
      mx <- asNum x
      my <- asNum y
      case (mx, my) of
        (Just t, Just u) -> f t u
        _ -> (,) "true" <$> fresh
    fragment vs = case (b, vs, args) of
      ("length", [s], _) -> one s $ \x -> asStr x >>= maybe fresh (\t -> do
        -- Bounded as a number: of the string itself, Z3 decides a
        -- pattern of a joined string far worse.
        n <- named ("(to_real (str.len " <> t <> "))")
        axiom ("(< " <> n <> " " <> countBound <> ".0)")
        pure (SNum n))
      ("size", [xs], _) -> one xs $ \x -> asSize x >>= maybe fresh (\n -> SNum <$> named ("(to_real " <> n <> ")"))
      ("is_empty", [xs], _) -> one xs $ \x -> asSize x >>= maybe fresh (\n -> pure (SBool ("(= " <> n <> " 0)")))
      ("floor", [x], _) -> one x $ \y -> asNum y >>= maybe fresh (fmap SNum . floorOf)
      ("is_integer", [x], _) -> one x $ \y -> asNum y >>= maybe fresh (\t -> pure (SBool ("(is_int " <> t <> ")")))
      -- A literal needle is a language, as a pattern is: Z3 reasons
      -- with it alongside the patterns a string is known to match,
      -- where of a 'str.contains' beside them it often cannot decide.
      ("contains", [s], _ : Core _ (CStrLit needle) : _) -> containsLit s needle
      ("contains", [s, _], _ : Core _ (CStrLit needle) : _) -> containsLit s needle
      ("contains", [s, t], _) -> do
        ms <- asStr s
        mt <- asStr t
        case (ms, mt) of
          (Just x, Just y) -> pure (SBool ("(str.contains " <> x <> " " <> y <> ")"))
          _ -> fresh
      ("index_of", [s, t], _) -> str2 s t $ \x y -> SNum <$> named ("(to_real (str.indexof " <> x <> " " <> y <> " 0))")
      -- Both ends clamped to the string, and of whole numbers exactly
      -- SMT-LIB's str.substr; of any other, a part of the string.
      ("substring", [s, a, z], _) -> str1 s $ \x -> do
        ma <- asNum a
        mz <- asNum z
        v <- strVar =<< freshName "_"
        axiom ("(str.contains " <> x <> " " <> v <> ")")
        case (ma, mz) of
          (Just lo, Just hi) -> do
            let len = "(to_real (str.len " <> x <> "))"
                clampTo t = "(ite (< " <> t <> " 0.0) 0.0 (ite (> " <> t <> " " <> len <> ") " <> len <> " " <> t <> "))"
                count = "(- " <> clampTo hi <> " " <> clampTo lo <> ")"
            axiom ("(=> (and (is_int " <> lo <> ") (is_int " <> hi <> ")) (= " <> v <> " (str.substr " <> x <> " (to_int " <> clampTo lo <> ") (to_int (ite (< " <> count <> " 0.0) 0.0 " <> count <> ")))))")
          _ -> pure ()
        pure (SStr v)
      -- A part of the string.
      ("trim", [s], _) -> str1 s $ \x -> do
        v <- strVar =<< freshName "_"
        axiom ("(str.contains " <> x <> " " <> v <> ")")
        pure (SStr v)
      -- Letters changed, and no line break made or taken away; empty
      -- when the string is.
      ("to_lower", [s], _) -> recased s
      ("to_upper", [s], _) -> recased s
      ("repeat", [s, _], args') -> str1 s $ \x -> do
        v <- strVar =<< freshName "_"
        keeps v [x]
        case args' of
          Core _ (CStrLit lit) : _ | T.all (<= maxChar) lit -> axiom ("(str.in_re " <> v <> " (re.* (str.to_re " <> strLit lit <> ")))")
          _ -> pure ()
        pure (SStr v)
      ("pad_start", [s, _, p], _ : _ : padArg : _) -> padded True s p padArg
      ("pad_end", [s, _, p], _ : _ : padArg : _) -> padded False s p padArg
      -- Each element a part of the string.
      ("split", [s, _], _) -> str1 s $ \x -> do
        m <- sizeVar =<< freshName "_"
        e <- strVar =<< freshName "_"
        modify (\st -> st {sElements = Map.insert m ("(str.contains " <> x <> " " <> e <> ")", SStr e) (sElements st)})
        pure (SArr m Nothing)
      -- Every occurrence replaced, left to right, as SMT-LIB's
      -- str.replace_all does: of an empty one, none.
      ("replace", [s, f, t], _) -> do
        ms <- mapM asStr [s, f, t]
        case sequence ms of
          Just [x, y, z] -> pure (SStr ("(str.replace_all " <> x <> " " <> y <> " " <> z <> ")"))
          _ -> fresh
      ("starts_with", [s], _ : Core _ (CStrLit needle) : _) -> affixLit Affix.startsWith s needle
      ("starts_with", [s, _], _ : Core _ (CStrLit needle) : _) -> affixLit Affix.startsWith s needle
      ("starts_with", [s, t], _) -> affix "str.prefixof" s t
      ("ends_with", [s], _ : Core _ (CStrLit needle) : _) -> affixLit Affix.endsWith s needle
      ("ends_with", [s, _], _ : Core _ (CStrLit needle) : _) -> affixLit Affix.endsWith s needle
      ("ends_with", [s, t], _) -> affix "str.suffixof" s t
      ("contains_array", [SArr _ (Just es), x], _) -> SBool . disj <$> mapM (equal x) es
      ("regex_test", [s], _ : Core _ (CStrLit pat) : _) -> regex b searchRegex s pat
      ("regex_test", [s, _], _ : Core _ (CStrLit pat) : _) -> regex b searchRegex s pat
      ("regex_full_test", [s], _ : Core _ (CStrLit pat) : _) -> regex b wholeRegex s pat
      ("regex_full_test", [s, _], _ : Core _ (CStrLit pat) : _) -> regex b wholeRegex s pat
      _ -> fresh
    one x f = snd <$> each x (fmap ((,) "true") . f)
    str1 x f = asStr x >>= maybe fresh f
    str2 x y f = do
      mx <- asStr x
      my <- asStr y
      maybe fresh id (f <$> mx <*> my)
    -- That a string holds a line break only when one of others does.
    keeps v xs = forM_ ["\n", "\r"] $ \c ->
      axiom ("(=> " <> hasChar v c <> " (or false " <> T.unwords [hasChar x c | x <- xs] <> "))")
    hasChar t c = "(str.in_re " <> t <> " (re.++ re.all (str.to_re " <> strLit c <> ") re.all))"
    recased s = str1 s $ \x -> do
      v <- strVar =<< freshName "_"
      axiom ("(= (= " <> x <> " \"\") (= " <> v <> " \"\"))")
      forM_ ["\n", "\r"] $ \c -> axiom ("(= " <> hasChar v c <> " " <> hasChar x c <> ")")
      pure (SStr v)
    -- The string, after or before a fill of the characters of the pad.
    padded atStart s p padArg = str2 s p $ \x y -> do
      fill <- strVar =<< freshName "_"
      keeps fill [y]
      case padArg of
        Core _ (CStrLit lit) | T.all (<= maxChar) lit ->
          axiom ("(str.in_re " <> fill <> " (re.* " <> charsOf lit <> "))")
        _ -> pure ()
      pure (SStr (if atStart then "(str.++ " <> fill <> " " <> x <> ")" else "(str.++ " <> x <> " " <> fill <> ")"))
    charsOf lit = case [ "(str.to_re " <> strLit (T.singleton c) <> ")" | c <- nub (T.unpack lit)] of
      [] -> "re.none"
      [r] -> r
      rs -> "(re.union " <> T.unwords rs <> ")"
    -- That a string begins or ends with another: Z3 names the part
    -- first.
    affix f s t = do
      ms <- asStr s
      mt <- asStr t
      case (ms, mt) of
        (Just x, Just y) -> pure (SBool ("(" <> f <> " " <> y <> " " <> x <> ")"))
        _ -> fresh
    disj ts = case ts of
      [] -> "false"
      [t] -> t
      _ -> "(or " <> T.unwords ts <> ")"
    containsLit = affixLit Affix.containsLit
    -- A literal needle of a string joined from parts is asked of each
    -- part ("Language.Lask.Prover.Affix"), and of any other string as a
    -- language. One too long to split is asked of the whole string.
    affixLit f s needle = asStr s >>= maybe fresh (\x -> pure (SBool (f' (T.unpack needle) x)))
      where
        f' n x
          | length n <= maxSplit = f n (Affix.parts x)
          | otherwise = f n [Affix.Term x]
        maxSplit = 32
    -- A pattern is the language of the strings it matches in, or that
    -- it matches the whole of, when it is read exactly
    -- ("Language.Lask.Prover.Regex"); otherwise a predicate about which
    -- nothing is known but that the same built-in of the same pattern
    -- gives the same answer of the same string.
    regex _ lang s pat
      | Just re <- lang pat = asStr s >>= maybe fresh (\t -> pure (SBool ("(str.in_re " <> t <> " " <> re <> ")")))
    regex fn _ s pat = do
      known <- gets (Map.lookup (fn, pat) . sRegex)
      f <- case known of
        Just f -> pure f
        Nothing -> do
          n <- gets (Map.size . sRegex)
          let f = "|regex " <> T.pack (show n) <> "|"
          modify (\st -> st {sRegex = Map.insert (fn, pat) f (sRegex st)})
          declare f ("(declare-fun " <> f <> " (String) Bool)")
          pure f
      asStr s >>= maybe fresh (\t -> pure (SBool ("(" <> f <> " " <> t <> ")")))

-- | A part of an interpolated string as the string it puts there
-- (spec 6.6): a string itself, a boolean or null as it is written, a
-- number as a text that is not empty, and anything else as a string
-- of which nothing is known.
interpolated :: Env -> CorePart -> M (Term, Term)
interpolated env p = case p of
  CPText t
    | T.all (<= maxChar) t -> pure ("true", strLit t)
    | otherwise -> (,) "true" <$> unknownStr
  CPExpr (Core _ (CNumber n)) -> pure ("true", strLit (formatNumber n))
  CPExpr e -> do
    (d, s) <- tr env e
    (,) d <$> case s of
      SStr t -> pure t
      SBool b -> pure ("(ite " <> b <> " \"true\" \"false\")")
      SNull -> pure "\"null\""
      SNum n -> do
        v <- unknownStr
        axiom ("(>= (str.len " <> v <> ") 1)")
        mapM_ axiom (wholeText n v)
        pure v
      SCases _ -> asStr s >>= maybe unknownStr pure
      _ -> unknownStr
  where
    unknownStr = strVar =<< freshName "_"
    -- A whole number is written with its digits alone, and a minus sign
    -- when it is negative (spec 6.6).
    wholeText n v =
      let magnitude = "(to_int (ite (< " <> n <> " 0.0) (- " <> n <> ") " <> n <> "))"
          digits = "(str.from_int " <> magnitude <> ")"
          -- Stated as well as a language: Z3 does not derive it from
          -- str.from_int against a regular expression.
          digitsRe = "(re.+ (re.range \"0\" \"9\"))"
          shape = "(ite (< " <> n <> " 0.0) (str.in_re " <> v <> " (re.++ (str.to_re \"-\") " <> digitsRe <> ")) (str.in_re " <> v <> " " <> digitsRe <> "))"
       in -- Apart, so that a weaker question can know the shape
          -- without the digits ('decide').
          [ "(=> (is_int " <> n <> ") (= " <> v <> " (ite (< " <> n <> " 0.0) (str.++ \"-\" " <> digits <> ") " <> digits <> ")))",
            "(=> (is_int " <> n <> ") " <> shape <> ")"
          ]

-- | A call of a declared function: each refined parameter is a
-- crossing, and the result satisfies the function's refined result.
call :: Env -> Span -> FilePath -> Text -> [Core] -> [(Text, Core)] -> M (Term, Sym)
call env callSpan p n pos kws = do
  rp <- mapM (tr env) pos
  rk <- mapM (\(k, a) -> (,) k <$> tr env a) kws
  let d = conj (map fst rp <> map (fst . snd) rk)
  callee <- gets (Map.lookup (p, n) . cpDecls . sCore)
  case callee of
    Just cd
      | CLam lam <- coreF (cdCore cd) -> do
          let npos = length (lamPositional lam)
              -- The arguments past the positional parameters are the
              -- elements of the variadic one, each a crossing of its own.
              extra = drop npos (zip pos (map snd rp))
              variadic = [(x, SArr (T.pack (show (length extra))) (Just (map snd extra))) | Just x <- [lamVariadic lam]]
              given = zip (lamPositional lam) (map snd rp) <> variadic <> [(k, s) | (k, (_, s)) <- rk]
              typeOf x = lookup x (paramTypes (cdParams cd) lam)
          -- What a parameter left to its default is given. The
          -- crossings inside a default are the function's own, proven
          -- where it is declared: not again at each call.
          defaults <- forM [(x, dc) | (x, Just dc) <- lamKeywords lam, x `notElem` map fst given] $ \(x, dc) -> do
            (_, s) <- unrecorded (tr env {eLocals = Map.fromList given} dc)
            pure (x, (s, dc))
          others <- forM [x | x <- lamPositional lam <> map fst (lamKeywords lam), x `notElem` map fst given <> map fst defaults] $ \x ->
            (,) x <$> freshOf x (fromMaybe TyAny (typeOf x))
          let params = given <> [(x, s) | (x, (s, _)) <- defaults] <> others
              penv = env {eLocals = Map.fromList params}
              what pc = "parameter '" <> pcName pc <> "' of " <> lamName lam
          forM_ (lamChecks lam) $ \pc ->
            case lookup (pcName pc) params of
              Just s
                | Just (pcName pc) == lamVariadic lam,
                  KArray e <- pcContract pc ->
                    forM_ (zip [0 :: Int ..] extra) $ \(i, (a, x)) ->
                      forM_ (crossingParts a x e) $ \(path, y, pk) ->
                        obligation env (coreSpan a) (what pc <> pathText (("[" <> T.pack (show i) <> "]") : path)) pk (d : ePath env) y (\f -> contractGoal (f penv) y pk)
                | otherwise -> do
                    let written = case argOf lam pc of
                          Just a -> Just a
                          Nothing -> snd <$> lookup (pcName pc) defaults
                        sp = maybe callSpan coreSpan (argOf lam pc)
                        parts = maybe (partsOf [] s (pcContract pc)) (\a -> crossingParts a s (pcContract pc)) written
                    forM_ parts $ \(path, y, pk) ->
                      obligation env sp (what pc <> pathText path) pk (d : ePath env) y (\f -> contractGoal (f penv) y pk)
              Nothing -> pure ()
          r <- case cdType cd of
            TyFun _ rt -> freshOf ("result of " <> n) rt
            _ -> fresh
          held <- case coreF (lamBody lam) of
            CCheck _ k _ -> do
              fromMaybe "true" <$> factOf penv r k
            _ -> pure "true"
          pure (conj [d, held], r)
    _ -> (,) d <$> fresh
  where
    argOf lam pc = case lookup (pcName pc) (zip (lamPositional lam) pos) of
      Just a -> Just a
      Nothing -> lookup (pcName pc) kws

-- | The types of a function's parameters.
paramTypes :: Maybe StaticParams -> Lam -> [(Text, Type)]
paramTypes sps lam = case sps of
  Just s -> spPositional s <> spKeywords s
  Nothing -> case lamType lam of
    TyFun ts _ -> zip (lamPositional lam) ts
    _ -> []

-- | An array an iteration over one of size @n@ builds: its size so
-- related to @n@, and an element of it, under the condition that it is
-- one ('sElements').
built :: Text -> Term -> Term -> Sym -> M Sym
built rel n given element = do
  name <- freshName "_"
  m <- sizeVar name
  axiom (rel <> " " <> m <> " " <> n <> ")")
  modify (\st -> st {sElements = Map.insert m (given, element) (sElements st)})
  pure (SArr m Nothing)

-- | A fresh value of the sort of one given.
like :: Sym -> M Sym
like s = case s of
  SNum _ -> SNum <$> (numVar =<< freshName "_")
  SStr _ -> SStr <$> (strVar =<< freshName "_")
  _ -> fresh

-- | That a contract holds of what @reduce@ gives, by induction over the
-- elements: of the initial value, and of what the function gives of
-- any value that satisfies it and any element, as every element is
-- known to be. Nothing of any other value.
induction :: Env -> Sym -> Contract -> M (Maybe Term)
induction env s k = do
  red <- case s of
    SNum t -> gets (Map.lookup t . sReduces)
    SStr t -> gets (Map.lookup t . sReduces)
    _ -> pure Nothing
  case red of
    Nothing -> pure Nothing
    Just (Reduction renv z ek bounds lam) -> unrecorded $ do
      acc <- like z
      (given, _, (db, r)) <- lambdaOf'' renv Nothing [Nothing, ek] [PSym acc, maybe PNone (PNumber . between) bounds] lam
      held <- factOf env acc k
      base <- contractGoal env z k
      step <- contractGoal env r k
      pure $ (\b st -> conj [b, implies (conj [fromMaybe "true" held, given, db]) st]) <$> base <*> step

-- | Strings joined, one term.
joined :: [Term] -> Term
joined ts = case ts of
  [] -> "\"\""
  [t] -> t
  _ -> "(str.++ " <> T.unwords ts <> ")"

-- | That a string holds a character.
lineIn :: Term -> Text -> Term
lineIn t c = "(str.in_re " <> t <> " (re.++ re.all (str.to_re " <> strLit c <> ") re.all))"

-- | What a size and a length are below (spec 4.7): no array or string
-- held in memory comes near it, and a sum of a few of them stays well
-- within the range of a Number.
countBound :: Term
countBound = "1000000000000000"

-- | The integers from one bound up to another, of a number.
between :: (Term, Term) -> Term -> Term
between (lo, hi) e = "(and (is_int " <> e <> ") (>= " <> e <> " " <> lo <> ") (< " <> e <> " " <> hi <> "))"

-- | The bounds of an array @range@ built, or of one made of its elements.
rangeOf :: Sym -> M (Maybe (Term, Term))
rangeOf s = case s of
  SArr n _ -> gets (Map.lookup n . sRanges)
  _ -> pure Nothing

-- | An array of elements of the arrays given, of a size so related to
-- theirs: what is known of every element of each of them is of every
-- element of it, and so is the element an iteration or @range@ built
-- them of, when there is one array.
partOf :: [Sym] -> ([Term] -> Term -> Term) -> M Sym
partOf xs rel = case traverse sizeOf xs of
  Nothing -> fresh
  Just ns -> do
    m <- sizeVar =<< freshName "_"
    axiom (rel ns m)
    st <- get
    let elementsOf n = [e | KArray e <- concatMap within (fromMaybe [] (Map.lookup n (sKnown st)))]
        common = case map elementsOf ns of
          e : es -> [KArray k | k <- nub e, all (k `elem`) es]
          [] -> []
        one f = case ns of
          [n] -> maybe id (Map.insert m) (Map.lookup n (f st))
          _ -> id
    put
      st
        { sKnown = if null common then sKnown st else Map.insert m common (sKnown st),
          sElements = one sElements (sElements st),
          sRanges = one sRanges (sRanges st),
          sParts = Map.insert m xs (sParts st)
        }
    pure (SArr m Nothing)
  where
    sizeOf x = case x of
      SArr n _ -> Just n
      _ -> Nothing

-- | The size of @slice(xs, start, end)@ (15.4): both clamped to the
-- array, when both are whole; and no more than the array otherwise.
sliceSize :: [Term] -> Term -> Term -> Term -> Term
sliceSize ns m start end =
  let n = "(to_real " <> T.concat ns <> ")"
      clampTo t = "(ite (< " <> t <> " 0.0) 0.0 (ite (> " <> t <> " " <> n <> ") " <> n <> " " <> t <> "))"
      size = "(- " <> clampTo end <> " " <> clampTo start <> ")"
      exact = "(= (to_real " <> m <> ") (ite (< " <> size <> " 0.0) 0.0 " <> size <> "))"
   in "(and (<= " <> m <> " " <> T.concat ns <> ") (=> (and (is_int " <> start <> ") (is_int " <> end <> ")) " <> exact <> "))"

-- | A lambda, with what is known of its positional parameters by the
-- call it is given to: an element of an array whose elements satisfy a
-- contract satisfies it.
lambda :: Env -> Maybe StaticParams -> [Maybe Contract] -> Lam -> M ()
lambda env sps hints lam = () <$ lambdaOf env sps hints lam

-- | 'lambda', with what its parameters are known to satisfy, its
-- positional parameters, and its body.
lambdaOf :: Env -> Maybe StaticParams -> [Maybe Contract] -> Lam -> M (Term, [Sym], (Term, Sym))
lambdaOf env sps hints = lambdaOf' env sps hints Nothing

-- | 'lambdaOf', with what is known of its first positional parameter,
-- a number, as well.
lambdaOf' :: Env -> Maybe StaticParams -> [Maybe Contract] -> Maybe (Term -> Term) -> Lam -> M (Term, [Sym], (Term, Sym))
lambdaOf' env sps hints fact = lambdaOf'' env sps hints [maybe PNone PNumber fact]

-- | What is known of a positional parameter of a lambda, besides its
-- contract: nothing, that it is a number of which a fact holds, or the
-- value it is.
data ParamHint = PNone | PNumber (Term -> Term) | PSym Sym

-- | 'lambdaOf', with what is known of each positional parameter, by
-- position.
lambdaOf'' :: Env -> Maybe StaticParams -> [Maybe Contract] -> [ParamHint] -> Lam -> M (Term, [Sym], (Term, Sym))
lambdaOf'' env sps hints paramHints lam = do
  let types = paramTypes sps lam
      hintAt i = case drop i paramHints of
        h : _ -> h
        [] -> PNone
      factAt i = case hintAt i of
        PNumber f -> Just f
        _ -> Nothing
  params <- forM (zip [0 ..] (lamPositional lam <> map fst (lamKeywords lam))) $ \(i, x) -> do
    name <- freshName x
    s <- case hintAt i of
      -- An element of a range is a number, whatever the parameter
      -- is written to be.
      PNumber _ -> SNum <$> numVar name
      PSym given -> pure given
      PNone -> symOf name (fromMaybe TyAny (lookup x types))
    pure (x, s)
  -- Facts of the call, not axioms: they hold only where the function
  -- is called, as of an element of an array that has one.
  let numeric = [f v | (i, (_, SNum v)) <- zip [0 ..] params, Just f <- [factAt i]]
  variadic <- forM (lamVariadic lam) $ \x -> do
    name <- freshName x
    s <- symOf name (TyArray TyAny)
    pure (x, s)
  -- What is known of a parameter by the call holds only where it is
  -- called, not as an axiom: of an array whose elements cannot be, a
  -- function given its elements is never called.
  hinted <- forM (zip (map snd params) hints) $ \(s, h) -> maybe (pure Nothing) (factOf env s) h
  let locals = Map.union (Map.fromList (params <> maybe [] pure variadic)) (eLocals env)
      env0 = env {eLocals = locals, eShown = reverse params <> eShown env}
  facts <- forM (lamChecks lam) $ \pc ->
    case lookup (pcName pc) params of
      Just s -> do
        factOf env0 s (pcContract pc)
      Nothing -> pure Nothing
  let known = numeric <> catMaybes hinted <> catMaybes facts
      env' = assume known env0
  forM_ [dc | (_, Just dc) <- lamKeywords lam] (tr env')
  body <- tr env' (lamBody lam)
  pure (conj known, [p | (x, p) <- params, x `elem` lamPositional lam], body)

-- | A block: each statement evaluated where the ones before it did not
-- fail.
block :: Env -> [CoreStmt] -> M (Term, Sym)
block env stmts = case stmts of
  [] -> pure ("true", SNull)
  [CSExpr e] -> tr env e
  CSExpr e : rest -> do
    (d, _) <- tr env e
    (d', v) <- block (assume [d] env) rest
    pure (conj [d, implies d d'], v)
  CSBind x e : rest -> do
    (d, s) <- tr env e
    let env' = (assume [d] env) {eLocals = Map.insert x s (eLocals env), eShown = (x, s) : eShown env}
    (d', v) <- block env' rest
    pure (conj [d, implies d d'], v)

-- | A top-level value, and what is known of it where it is declared,
-- once: known where it is read, which it is only when it was evaluated
-- and so held to its contract, not as an axiom.
topValue :: FilePath -> Text -> M (Term, Sym)
topValue p n = do
  met <- gets (Map.lookup (p, n) . sTops)
  case met of
    Just r -> pure r
    Nothing -> do
      cd <- gets (Map.lookup (p, n) . cpDecls . sCore)
      case cd of
        Just d
          | Just k <- checkedContract (cdCore d) -> do
              s <- freshOf n (cdType d)
              modify (\st -> st {sTops = Map.insert (p, n) ("true", s) (sTops st)})
              f <- fromMaybe "true" <$> factOf emptyEnv s k
              modify (\st -> st {sTops = Map.insert (p, n) (f, s) (sTops st)})
              pure (f, s)
          | CNumber x <- coreF (cdCore d) -> pure ("true", SNum (realLit x))
          | CStrLit x <- coreF (cdCore d), T.all (<= maxChar) x -> pure ("true", SStr (strLit x))
          | CBool b <- coreF (cdCore d) -> pure ("true", SBool (if b then "true" else "false"))
          | otherwise -> do
              s <- freshOf n (cdType d)
              modify (\st -> st {sTops = Map.insert (p, n) ("true", s) (sTops st)})
              pure ("true", s)
        Nothing -> (,) "true" <$> fresh
  where
    checkedContract c = case coreF c of
      CCheck _ k _ -> Just k
      _ -> Nothing

-- | The parts of a value that are crossings ('partsOf'), the value as
-- written given: a part written as a @cast@, or inside one, is the
-- program's own word that it is checked when it runs (15.8), and is
-- not one.
crossingParts :: Core -> Sym -> Contract -> [([Text], Sym, Contract)]
crossingParts c s k = [part | part@(path, _, _) <- partsOf [] s k, not (any (maybe False isCast . (`writtenAt` c)) (inits path))]
  where
    isCast x = case coreF x of
      CCast {} -> True
      _ -> False

-- | The part of an expression at a path 'partsOf' gives, when it is
-- written out as array and record literals down to it.
writtenAt :: [Text] -> Core -> Maybe Core
writtenAt path c = case path of
  [] -> Just c
  p : rest -> case coreF c of
    CArray es
      | Just i <- readMaybe . T.unpack =<< (T.stripSuffix "]" =<< T.stripPrefix "[" p),
        i >= 0,
        e : _ <- drop i es ->
          writtenAt rest e
    CRecordLit fs
      | Just f <- T.stripPrefix "." p,
        Just e <- lookup f fs ->
          writtenAt rest e
    _ -> Nothing

-- | Where a part is in a value, as the check at run time names it:
-- @ at [1].port@.
pathText :: [Text] -> Text
pathText path = if null path then "" else " at " <> T.dropWhile (== '.') (T.concat path)

-- | The parts of a value a contract is checked on, each with where it
-- is in the value: the elements of an array literal and the fields of
-- a record literal, with their own contracts; the value itself for
-- anything else.
partsOf :: [Text] -> Sym -> Contract -> [([Text], Sym, Contract)]
partsOf path s k = case (k, s) of
  (KArray e, SArr _ (Just es)) -> concat [partsOf (path <> ["[" <> T.pack (show i) <> "]"]) x e | (i, x) <- zip [0 :: Int ..] es]
  (KRecord fs, SRec vs) -> concat [partsOf (path <> ["." <> f]) v fk | (f, fk) <- fs, Just v <- [lookup f vs]]
  _ -> [(path, s, k)]

-- | The contract every element of an array is known to satisfy: of
-- the contract it is known to satisfy, or of the type that contract
-- refines.
elementOf :: Sym -> M (Maybe Contract)
elementOf s = case s of
  SArr n _ -> do
    ks <- gets (fromMaybe [] . Map.lookup n . sKnown)
    pure (case [e | KArray e <- concatMap within ks] of
      e : _ -> Just e
      [] -> Nothing)
  _ -> pure Nothing

-- | The contract every value of a map is known to satisfy.
valueOf :: Sym -> M (Maybe Contract)
valueOf s = case s of
  SVar v -> do
    ks <- gets (fromMaybe [] . Map.lookup v . sKnown)
    pure (case [e | KMap e <- concatMap within ks] of
      e : _ -> Just e
      [] -> Nothing)
  _ -> pure Nothing

-- | A contract and those of the types it refines.
within :: Contract -> [Contract]
within k = case k of
  KWhere _ _ _ (Just inner) _ -> k : within inner
  _ -> [k]

-- | What is known of a value that satisfies a contract: it is
-- recorded as satisfying it, and what can be stated of it is, its
-- parts that cannot standing for what is known of them.
factOf :: Env -> Sym -> Contract -> M (Maybe Term)
factOf env s k = do
  know s k
  case s of
    SCases _ -> contractGoal env s k
    _ -> contractGoal1 env s k

-- | Record that a value of unknown sort satisfies a contract.
know :: Sym -> Contract -> M ()
know s k = case s of
  SVar v -> modify (\st -> st {sKnown = Map.insertWith (<>) v [k] (sKnown st)})
  SArr n _ | "|" `T.isPrefixOf` n -> modify (\st -> st {sKnown = Map.insertWith (<>) n [k] (sKnown st)})
  _ -> pure ()

-- | That a value satisfies a contract: that each predicate is evaluated
-- without failing, and holds. Nothing when it is not one the prover
-- can state.
contractGoal :: Env -> Sym -> Contract -> M (Maybe Term)
contractGoal env s k = do
  knownK <- case s of
    SVar v -> gets (fromMaybe [] . Map.lookup v . sKnown)
    SArr n _ -> gets (fromMaybe [] . Map.lookup n . sKnown)
    _ -> pure []
  if k `elem` knownK
    then pure (Just "true")
    else case s of
      SCases cs -> do
        gs <- forM cs $ \(g, x) -> fmap (implies g) <$> contractGoal env x k
        pure (conj <$> sequence gs)
      _ -> contractGoal1 env s k

-- | 'contractGoal' of a value that is not one of alternatives.
contractGoal1 :: Env -> Sym -> Contract -> M (Maybe Term)
contractGoal1 env s k = case k of
  KWhere held p _ inner _
    | Just h <- eHeld env, h /= held -> maybe (pure (Just "true")) (contractGoal env s) inner
    | Just only <- eOnly env, only /= p -> maybe (pure (Just "true")) (contractGoal env s) inner
  KWhere _ _ predicate inner _ -> do
    (d, v) <- tr env {eLocals = Map.insert "it" s (eLocals env)} predicate
    b <- asBool v
    rest <- maybe (pure (Just "true")) (contractGoal env s) inner
    pure $ case b of
      Just bt -> (\r -> conj [d, bt, r]) <$> rest
      Nothing -> Nothing
  KArray e -> case s of
    SArr _ (Just es) -> fmap conj . sequence <$> mapM (\x -> contractGoal env x e) es
    SArr n Nothing -> do
      known <- elementOf s
      element <- gets (Map.lookup n . sElements)
      case (known, element) of
        (Just e', _) | e' == e -> pure (Just "true")
        -- Of every element, which an empty array has none of: so
        -- that it is refuted only when one is there to break it.
        (_, Just (given, x)) -> fmap (\g -> "(or (= " <> n <> " 0) " <> implies given g <> ")") <$> contractGoal env x e
        -- Every element is one of the arrays it is made of.
        _ -> do
          parts' <- gets (Map.lookup n . sParts)
          case parts' of
            Just xs -> fmap conj . sequence <$> mapM (\x -> contractGoal env x k) xs
            Nothing -> pure Nothing
    _ -> pure Nothing
  KRecord fs -> case s of
    SRec vs -> fmap conj . sequence <$> sequence [contractGoal env v fk | (f, fk) <- fs, Just v <- [lookup f vs]]
    _ -> pure Nothing
  KUnion ms -> case [mk | (t, mk) <- ms, memberOf t] of
    [mk] -> maybe (pure (Just "true")) (contractGoal env s) mk
    _ -> pure Nothing
  KMap _ -> pure Nothing
  where
    memberOf t = case (t, s) of
      (TyNumber, SNum _) -> True
      (TyString, SStr _) -> True
      (TyBool, SBool _) -> True
      (TyNull, SNull) -> True
      (TyArray _, SArr _ _) -> True
      _ -> False

-- | Run a translation keeping none of the crossings it records.
unrecorded :: M a -> M a
unrecorded act = do
  before <- gets sObligations
  r <- act
  modify (\st -> st {sObligations = before})
  pure r

-- | Record a crossing: one of the predicates of each way they are
-- held, each with its goal.
obligation :: Env -> Span -> Text -> Contract -> [Term] -> Sym -> ((Env -> Env) -> M (Maybe Term)) -> M ()
obligation env sp what k facts value goalOf = forM_ (contractHeld k) $ \held -> do
  goal <- goalOf (\e -> e {eHeld = Just held})
  let predicates = nub (predicatesHeld held k)
  -- The goal of each predicate alone, when there are more, so that a
  -- refutation names only those it breaks.
  parts <-
    if length predicates > 1
      then fmap catMaybes . forM predicates $ \p -> fmap ((,) p) <$> unrecorded (goalOf (\e -> e {eHeld = Just held, eOnly = Just p}))
      else pure []
  alt <- induction env {eHeld = Just held} value k
  let shownOf x s = case s of
        SNum t -> [(t, x)]
        SStr t -> [(t, x)]
        SBool t -> [(t, x)]
        SRec fs -> concat [shownOf (x <> "." <> f) v | (f, v) <- fs]
        _ -> []
      shown = concat [shownOf x s | (x, s) <- eShown env]
  let ob =
        Obligation
          { obSpan = sp,
            obWhat = what,
            obPredicates = quoted predicates,
            obParts = parts,
            obHeld = held,
            obFacts = filter (/= "true") facts,
            obGoal = goal,
            obInductive = alt,
            obShown = shown
          }
  modify (\st -> st {sObligations = ob : sObligations st})
