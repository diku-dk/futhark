{-# LANGUAGE Strict #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
--
-- Perform general rule-based simplification based on data dependency
-- information.  This module will:
--
--    * Perform common-subexpression elimination (CSE).
--
--    * Hoist expressions out of loops (including lambdas) and
--    branches.  This is done as aggressively as possible.
--
--    * Apply simplification rules (see
--    "Futhark.Optimise.Simplification.Rules").
--
-- If you just want to run the simplifier as simply as possible, you
-- may prefer to use the "Futhark.Optimise.Simplify" module.
module Futhark.Optimise.Simplify.Engine
  ( -- * Monadic interface
    SimpleM,
    runSimpleM,
    SimpleOps (..),
    SimplifyOp,
    bindableSimpleOps,
    Env (envHoistBlockers, envRules),
    emptyEnv,
    asksEngineEnv,
    askVtable,
    localVtable,
    collectCerts,
    Protect,
    protectIf,

    -- * Hoisting
    HoistBlockers (..),
    neverBlocks,
    noExtraHoistBlockers,
    neverHoist,
    Block (..),
    BlockPred,
    blockWhen,
    orIf,
    hasFree,
    isConsumed,
    isConsuming,
    isFalse,
    isOp,
    isNotSafe,
    isDeviceMigrated,

    -- * Building blocks
    SimplifiableRep,
    Simplifiable (..),
    simplifyFun,
    simplifyStms,
    simplifyStmsWithUsage,
    simplifyLambda,
    simplifyLambdaNoHoisting,
    bindLParams,
    simplifyBody,
    ST.SymbolTable,
    hoistStms,
    blockIf,
    blockMigrated,
    enterLoop,
    constructBody,
    module Futhark.Optimise.Simplify.Rep,
  )
where

import Control.Monad
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Bitraversable
import Data.Either
import Data.List (find, inits, mapAccumL)
import Data.Map qualified as M
import Data.Maybe
import Futhark.Analysis.SymbolTable qualified as ST
import Futhark.Analysis.UsageTable qualified as UT
import Futhark.Construct
import Futhark.IR
import Futhark.IR.Prop.Aliases
import Futhark.Optimise.Simplify.Rep
import Futhark.Optimise.Simplify.Rule
import Futhark.Util (nubOrd)

data HoistBlockers rep = HoistBlockers
  { -- | Blocker for hoisting out of parallel loops.
    blockHoistPar :: BlockPred (Wise rep),
    -- | Blocker for hoisting out of sequential loops.
    blockHoistSeq :: BlockPred (Wise rep),
    -- | Blocker for hoisting out of branches.
    blockHoistBranch :: BlockPred (Wise rep),
    isAllocation :: Stm (Wise rep) -> Bool
  }

noExtraHoistBlockers :: HoistBlockers rep
noExtraHoistBlockers =
  HoistBlockers neverBlocks neverBlocks neverBlocks (const False)

neverHoist :: HoistBlockers rep
neverHoist =
  HoistBlockers alwaysBlocks alwaysBlocks alwaysBlocks (const False)

data Env rep = Env
  { envRules :: RuleBook (Wise rep),
    envHoistBlockers :: HoistBlockers rep,
    envVtable :: ST.SymbolTable (Wise rep)
  }

emptyEnv :: RuleBook (Wise rep) -> HoistBlockers rep -> Env rep
emptyEnv rules blockers =
  Env
    { envRules = rules,
      envHoistBlockers = blockers,
      envVtable = ST.empty
    }

-- | A function that protects a hoisted operation (if possible).  The
-- first operand is the condition of the t'Case' we have hoisted out of
-- (or equivalently, a boolean indicating whether a loop has nonzero
-- trip count).
type Protect m = SubExp -> Pat (LetDec (Rep m)) -> Op (Rep m) -> Maybe (m ())

type SimplifyOp rep op = op -> SimpleM rep (op, Stms (Wise rep))

data SimpleOps rep = SimpleOps
  { mkExpDecS ::
      ST.SymbolTable (Wise rep) ->
      Pat (LetDec (Wise rep)) ->
      Exp (Wise rep) ->
      SimpleM rep (ExpDec (Wise rep)),
    mkBodyS ::
      ST.SymbolTable (Wise rep) ->
      Stms (Wise rep) ->
      Result ->
      SimpleM rep (Body (Wise rep)),
    -- | Make a hoisted Op safe.  The SubExp is a boolean
    -- that is true when the value of the statement will
    -- actually be used.
    protectHoistedOpS :: Protect (Builder (Wise rep)),
    opUsageS :: Op (Wise rep) -> UT.UsageTable,
    simplifyOpS :: SimplifyOp rep (Op (Wise rep))
  }

bindableSimpleOps ::
  (SimplifiableRep rep, Buildable rep) =>
  SimplifyOp rep (Op (Wise rep)) ->
  SimpleOps rep
bindableSimpleOps =
  SimpleOps mkExpDecS' mkBodyS' protectHoistedOpS' (const mempty)
  where
    mkExpDecS' _ pat e = pure $ mkExpDec pat e
    mkBodyS' _ stms res = pure $ mkBody stms res
    protectHoistedOpS' _ _ _ = Nothing

newtype SimpleM rep a
  = SimpleM
      ( ReaderT
          (SimpleOps rep, Env rep)
          (State (VNameSource, Bool, Certs))
          a
      )
  deriving
    ( Applicative,
      Functor,
      Monad,
      MonadReader (SimpleOps rep, Env rep),
      MonadState (VNameSource, Bool, Certs)
    )

instance MonadFreshNames (SimpleM rep) where
  putNameSource src = modify $ \(_, b, c) -> (src, b, c)
  getNameSource = gets $ \(a, _, _) -> a

instance (SimplifiableRep rep) => HasScope (Wise rep) (SimpleM rep) where
  askScope = ST.toScope <$> askVtable
  lookupType name = do
    vtable <- askVtable
    case ST.lookupType name vtable of
      Just t -> pure t
      Nothing ->
        error $
          "SimpleM.lookupType: cannot find variable "
            ++ prettyString name
            ++ " in symbol table."

instance
  (SimplifiableRep rep) =>
  LocalScope (Wise rep) (SimpleM rep)
  where
  localScope types = localVtable (ST.insertScope types)

runSimpleM ::
  SimpleM rep a ->
  SimpleOps rep ->
  Env rep ->
  VNameSource ->
  ((a, Bool), VNameSource)
runSimpleM (SimpleM m) simpl env src =
  let (x, (src', b, _)) = runState (runReaderT m (simpl, env)) (src, False, mempty)
   in ((x, b), src')

askEngineEnv :: SimpleM rep (Env rep)
askEngineEnv = asks snd

asksEngineEnv :: (Env rep -> a) -> SimpleM rep a
asksEngineEnv f = f <$> askEngineEnv

askVtable :: SimpleM rep (ST.SymbolTable (Wise rep))
askVtable = asksEngineEnv envVtable

localVtable ::
  (ST.SymbolTable (Wise rep) -> ST.SymbolTable (Wise rep)) ->
  SimpleM rep a ->
  SimpleM rep a
localVtable f = local $ \(ops, env) -> (ops, env {envVtable = f $ envVtable env})

collectCerts :: SimpleM rep a -> SimpleM rep (a, Certs)
collectCerts m = do
  (a, b, old) <- get
  put (a, b, mempty)
  x <- m
  (a', b', cs) <- get
  put (a', b', old)
  pure (x, cs)

-- | Mark that we have changed something so we can run the simplifier again, to
-- a fixed point.
changed :: SimpleM rep ()
changed = modify $ \(src, _, cs) -> (src, True, cs)

-- | Run the computation and report whether it changed anything. If not, we can
-- reuse the original code, along with its precomputed information. This saves
-- on redundantly recomputing annotations, although the savings are likely
-- marginal.
collectChanged :: SimpleM rep a -> SimpleM rep (a, Bool)
collectChanged m = do
  (src, old, cs) <- get
  put (src, False, cs)
  x <- m
  (src', new, cs') <- get
  put (src', old || new, cs')
  pure (x, new)

usedCerts :: Certs -> SimpleM rep ()
usedCerts cs = modify $ \(a, b, c) -> (a, b, cs <> c)

-- | Indicate in the symbol table that we have descended into a loop.
enterLoop :: SimpleM rep a -> SimpleM rep a
enterLoop = localVtable ST.deepen

bindFParams :: [FParam (Wise rep)] -> SimpleM rep a -> SimpleM rep a
bindFParams params =
  localVtable $ ST.insertFParams params

bindLParams :: [LParam (Wise rep)] -> SimpleM rep a -> SimpleM rep a
bindLParams params =
  localVtable $ \vtable -> foldr ST.insertLParam vtable params

bindMerge ::
  [(FParam (Wise rep), SubExp, SubExpRes)] ->
  SimpleM rep a ->
  SimpleM rep a
bindMerge = localVtable . ST.insertLoopMerge

bindLoopVar :: VName -> IntType -> SubExp -> SimpleM rep a -> SimpleM rep a
bindLoopVar var it bound =
  localVtable $ ST.insertLoopVar var it bound

makeSafe :: Exp rep -> Maybe (Exp rep)
makeSafe (BasicOp (BinOp (SDiv t _) x y)) =
  Just $ BasicOp (BinOp (SDiv t Safe) x y)
makeSafe (BasicOp (BinOp (SCeilDiv t _) x y)) =
  Just $ BasicOp (BinOp (SCeilDiv t Safe) x y)
makeSafe (BasicOp (BinOp (SQuot t _) x y)) =
  Just $ BasicOp (BinOp (SQuot t Safe) x y)
makeSafe (BasicOp (BinOp (UDiv t _) x y)) =
  Just $ BasicOp (BinOp (UDiv t Safe) x y)
makeSafe (BasicOp (BinOp (UCeilDiv t _) x y)) =
  Just $ BasicOp (BinOp (UCeilDiv t Safe) x y)
makeSafe (BasicOp (BinOp (SMod t _) x y)) =
  Just $ BasicOp (BinOp (SMod t Safe) x y)
makeSafe (BasicOp (BinOp (SRem t _) x y)) =
  Just $ BasicOp (BinOp (SRem t Safe) x y)
makeSafe (BasicOp (BinOp (UMod t _) x y)) =
  Just $ BasicOp (BinOp (UMod t Safe) x y)
makeSafe _ =
  Nothing

emptyOfType :: (MonadBuilder m) => [VName] -> Type -> m (Exp (Rep m))
emptyOfType _ Mem {} =
  error "emptyOfType: Cannot hoist non-existential memory."
emptyOfType _ Acc {} =
  error "emptyOfType: Cannot hoist accumulator."
emptyOfType _ (Prim pt) =
  pure $ BasicOp $ SubExp $ Constant $ blankPrimValue pt
emptyOfType ctx_names (Array et shape _) = do
  let dims = map zeroIfContext $ shapeDims shape
  pure $ BasicOp $ Scratch et dims
  where
    zeroIfContext (Var v) | v `elem` ctx_names = intConst Int64 0
    zeroIfContext se = se

-- | Protect a hoisted statement by enclosing it in a branch (or doing something
-- smarter for certain statements).
protectIf ::
  (MonadBuilder m) =>
  Protect m ->
  (Exp (Rep m) -> Bool) ->
  SubExp ->
  Stm (Rep m) ->
  m ()
protectIf _ _ taken (Let pat aux (Match [cond] [Case [Just (BoolValue True)] taken_body] untaken_body (MatchDec if_ts MatchFallback))) = do
  cond' <- letSubExp "protect_cond_conj" $ BasicOp $ BinOp LogAnd taken cond
  auxing aux . letBind pat $
    Match [cond'] [Case [Just (BoolValue True)] taken_body] untaken_body $
      MatchDec if_ts MatchFallback
protectIf _ _ taken (Let pat aux (BasicOp (Assert cond msg))) = do
  not_taken <- letSubExp "loop_not_taken" $ BasicOp $ UnOp (Neg Bool) taken
  cond' <- letSubExp "protect_assert_disj" $ BasicOp $ BinOp LogOr not_taken cond
  auxing aux $ letBind pat $ BasicOp $ Assert cond' msg
protectIf protect _ taken (Let pat aux (Op op))
  | Just m <- protect taken pat op =
      auxing aux m
protectIf _ f taken (Let pat aux e)
  | f e =
      case makeSafe e of
        Just e' ->
          auxing aux $ letBind pat e'
        Nothing -> do
          taken_body <- eBody [pure e]
          untaken_body <-
            eBody $ map (emptyOfType $ patNames pat) (patTypes pat)
          if_ts <- expTypesFromPat pat
          auxing aux . letBind pat
            $ Match
              [taken]
              [Case [Just $ BoolValue True] taken_body]
              untaken_body
            $ MatchDec if_ts MatchFallback
protectIf _ _ _ stm =
  addStm stm

-- | We are willing to hoist potentially unsafe statements out of
-- loops, but they must be protected by adding a branch on top of
-- them.
protectLoopHoisted ::
  (SimplifiableRep rep) =>
  [(FParam (Wise rep), SubExp)] ->
  LoopForm ->
  SimpleM rep (a, b, Stms (Wise rep)) ->
  SimpleM rep (a, b, Stms (Wise rep))
protectLoopHoisted merge form m = do
  (x, y, stms) <- m
  ops <- asks $ protectHoistedOpS . fst
  stms' <- runBuilder_ $ do
    if not $ all (safeExp . stmExp) stms
      then do
        is_nonempty <- checkIfNonEmpty
        mapM_ (protectIf ops (not . safeExp) is_nonempty) stms
      else addStms stms
  pure (x, y, stms')
  where
    checkIfNonEmpty =
      case form of
        WhileLoop cond
          | Just (_, cond_init) <-
              find ((== cond) . paramName . fst) merge ->
              pure cond_init
          | otherwise ->
              -- The condition is loop-invariant, so the loop is either infinite
              -- or (if initially false) never entered at all.
              pure $ Var cond
        ForLoop _ it bound ->
          letSubExp "loop_nonempty" $
            BasicOp $
              CmpOp (CmpSlt it) (intConst it 0) bound

-- Produces a true subexpression if the pattern (as in a t'Case')
-- matches the subexpression.
matching ::
  (BuilderOps rep) =>
  [(SubExp, Maybe PrimValue)] ->
  Builder rep SubExp
matching = letSubExp "match" <=< eAll <=< sequence . mapMaybe cmp
  where
    cmp (se, Just (BoolValue True)) =
      Just $ pure se
    cmp (se, Just v) =
      Just . letSubExp "match_val" . BasicOp $
        CmpOp (CmpEq (primValueType v)) se (Constant v)
    cmp (_, Nothing) = Nothing

matchingExactlyThis ::
  (BuilderOps rep) =>
  [SubExp] ->
  [[Maybe PrimValue]] ->
  [Maybe PrimValue] ->
  Builder rep SubExp
matchingExactlyThis ses prior this = do
  prior_matches <- mapM (matching . zip ses) prior
  letSubExp "matching_just_this"
    =<< eBinOp
      LogAnd
      (eUnOp (Neg Bool) (eAny prior_matches))
      (eSubExp =<< matching (zip ses this))

-- | We are willing to hoist potentially unsafe statements out of
-- matches, but they must be protected by adding a branch on top of
-- them.  (This means such hoisting is not worth it unless they are in
-- turn hoisted out of a loop somewhere.)
--
-- 'MatchEquiv' is a special case, because we do not protect those statements.
-- This is because the safety of those statements may not depend on the
-- scrutinee - after all, the semantics of 'MatchEquiv' is that we can replace
-- the branch with either body.
protectCaseHoisted ::
  (SimplifiableRep rep) =>
  MatchSort ->
  -- | Scrutinee.
  [SubExp] ->
  -- | Pattern of previosu cases.
  [[Maybe PrimValue]] ->
  -- | Pattern of this case.
  [Maybe PrimValue] ->
  SimpleM rep (Stms (Wise rep), a) ->
  SimpleM rep (Stms (Wise rep), a)
protectCaseHoisted MatchEquiv _ _ _ m = m
protectCaseHoisted _ ses prior vs m = do
  (hoisted, x) <- m
  ops <- asks $ protectHoistedOpS . fst
  hoisted' <- runBuilder_ $ do
    if not $ all (safeExp . stmExp) hoisted
      then do
        cond' <- matchingExactlyThis ses prior vs
        mapM_ (protectIf ops unsafeOrCostly cond') hoisted
      else addStms hoisted
  pure (hoisted', x)
  where
    unsafeOrCostly e = not (safeExp e) || not (cheapExp e)

-- | Statements that are not worth hoisting out of loops, because they
-- are unsafe, and added safety (by 'protectLoopHoisted') may inhibit
-- further optimisation.
notWorthHoisting :: (ASTRep rep) => BlockPred rep
notWorthHoisting _ _ (Let pat _ e) =
  blockWhen $ not (safeExp e) && any ((> 0) . arrayRank) (patTypes pat)

-- Top-down simplify a statement (including copy propagation into the
-- pattern and such).  Does not recurse into any sub-Bodies or Ops.
nonrecSimplifyStm ::
  (SimplifiableRep rep) =>
  Stm (Wise rep) ->
  SimpleM rep (Stm (Wise rep))
nonrecSimplifyStm stm@(Let pat (StmAux cs attrs loc (_, dec)) e) = do
  (stm', changed') <- collectChanged $ do
    cs' <- simplify cs
    (e', e_cs) <- collectCerts $ simplifyExpBase e
    (pat', pat_cs) <- collectCerts $ traverse (simplify . snd) pat
    let aux' = StmAux (cs' <> e_cs <> pat_cs) attrs loc dec
    pure $ mkWiseStm pat' aux' e'
  pure $ if changed' then stm' else stm

-- Bottom-up simplify a statement.  Recurses into sub-Bodies and Ops.
-- Does not copy-propagate into the pattern and similar, as it is
-- assumed 'nonrecSimplifyStm' has already touched it (and worst case,
-- it'll get it on the next round of the overall fixpoint iteration.)
recSimplifyStm ::
  (SimplifiableRep rep) =>
  Stm (Wise rep) ->
  UT.UsageTable ->
  SimpleM rep (Stms (Wise rep), Stm (Wise rep))
recSimplifyStm stm@(Let pat (StmAux cs attrs loc (_, dec)) e) usage = do
  (((e', e_hoisted), e_cs), changed') <-
    collectChanged . collectCerts $ simplifyExp (usage <> UT.usageInPat pat) pat e
  let aux' = StmAux (cs <> e_cs) attrs loc dec
  pure $
    if changed' || e_cs /= mempty
      then (e_hoisted, mkWiseStm (removePatWisdom pat) aux' e')
      else (mempty, stm)

-- | Recompute the annotations a statement. Many rules reuse the original
-- pattern after changing the expression, which can leave e.g. stale alias
-- information. Ideally the rules would not do this, but it is easier to handle
-- it once, here, than to fix every rule.
reinformStm :: (SimplifiableRep rep) => Stm (Wise rep) -> Stm (Wise rep)
reinformStm (Let pat aux e) = mkWiseStm (removePatWisdom pat) (snd <$> aux) e

-- | The hoisting decision for a single statement. We use the
-- terminology "hoisted" for a statement that is hoisted, and "kept"
-- for a statement that is not hoisted.
data Hoist rep
  = Keep (Stm rep)
  | Hoist (Stm rep)
  | -- | Hoisted only if a hoisted statement depends on it ('SoftBlock').
    HoistIfNeeded (Stm rep)

-- | Finalise the hoisting decisions. First, a top-down pass keeps any
-- statement that depends on a kept statement. Then a bottom-up pass
-- keeps any 'HoistIfNeeded' statement that no remaining hoisted
-- statement depends on. Keeping such a statement cannot affect any
-- other statement, so no further iteration is needed.
blockUnhoistedDeps ::
  (ASTRep rep) =>
  [Hoist rep] ->
  [Either (Stm rep) (Stm rep)]
blockUnhoistedDeps = snd . foldr pruneUnneeded (mempty, []) . snd . mapAccumL block mempty
  where
    block blocked (Keep stm) =
      (blocked <> namesFromList (provides stm), Keep stm)
    block blocked h
      | blocked `namesIntersect` freeIn (hoistStm h) =
          (blocked <> namesFromList (provides (hoistStm h)), Keep (hoistStm h))
      | otherwise =
          (blocked, h)

    pruneUnneeded (Keep stm) (needed, stms) =
      (needed, Left stm : stms)
    pruneUnneeded (Hoist stm) (needed, stms) =
      (needed <> freeIn stm, Right stm : stms)
    pruneUnneeded (HoistIfNeeded stm) (needed, stms)
      | any (`nameIn` needed) (provides stm) =
          (needed <> freeIn stm, Right stm : stms)
      | otherwise =
          (needed, Left stm : stms)

    hoistStm (Keep stm) = stm
    hoistStm (Hoist stm) = stm
    hoistStm (HoistIfNeeded stm) = stm

hoistStms ::
  (SimplifiableRep rep) =>
  RuleBook (Wise rep) ->
  BlockPred (Wise rep) ->
  Stms (Wise rep) ->
  SimpleM rep (a, UT.UsageTable) ->
  SimpleM rep (a, Stms (Wise rep), Stms (Wise rep))
hoistStms rules block orig_stms final = do
  (a, blocked, hoisted) <- simplifyStmsBottomUp orig_stms
  unless (null hoisted) changed
  pure (a, stmsFromList blocked, stmsFromList hoisted)
  where
    simplifyStmsBottomUp stms = do
      opUsage <- asks $ opUsageS . fst
      let usageInStm stm =
            UT.usageInStm stm
              <> case stmExp stm of
                Op op -> opUsage op
                _ -> mempty
      (x, _, stms') <- hoistableStms usageInStm stms
      -- We need to do a final pass to ensure that nothing is hoisted past
      -- something that it depends on, and that nothing is needlessly hoisted.
      let (blocked, hoisted) = partitionEithers $ blockUnhoistedDeps stms'
      pure (x, blocked, hoisted)

    descend usageInStm stms m =
      case stmsHead stms of
        Nothing -> m
        Just (stms_h, stms_t) -> localVtable (ST.insertStm stms_h) $ do
          (x, usage, stms_t') <- descend usageInStm stms_t m
          process usageInStm stms_h stms_t' usage x

    process usageInStm stm stms usage x = do
      vtable <- askVtable
      res <- bottomUpSimplifyStm rules (vtable, usage) stm
      let keep =
            pure
              ( x,
                expandUsage usageInStm vtable usage stm
                  `UT.without` provides stm,
                Keep stm : stms
              )
          hoist how =
            pure
              ( x,
                expandUsage usageInStm vtable usage stm,
                how stm : stms
              )
      case res of
        Nothing ->
          -- Nothing to optimise - see if hoistable.
          case block vtable usage stm of
            NoBlock -> hoist Hoist
            SoftBlock -> hoist HoistIfNeeded
            HardBlock -> keep
        Just optimstms -> do
          changed
          descend usageInStm (fmap reinformStm optimstms) $ pure (x, usage, stms)

    hoistableStms usageInStm stms =
      case stmsHead stms of
        Nothing -> do
          (x, usage) <- final
          pure (x, usage, mempty)
        Just (stms_h, stms_t) -> do
          stms_h' <- nonrecSimplifyStm stms_h

          vtable <- askVtable
          simplified <- topDownSimplifyStm rules vtable stms_h'

          case simplified of
            Just newstms -> do
              changed
              hoistableStms usageInStm (fmap reinformStm newstms <> stms_t)
            Nothing -> do
              (x, usage, stms_t') <-
                localVtable (ST.insertStm stms_h') $
                  hoistableStms usageInStm stms_t
              if not $ any (`UT.isUsedDirectly` usage) $ provides stms_h'
                then do
                  -- Dead statement.
                  changed
                  pure (x, usage, stms_t')
                else do
                  (stms_h_stms, stms_h'') <- recSimplifyStm stms_h' usage
                  descend usageInStm stms_h_stms $
                    process usageInStm stms_h'' stms_t' usage x

provides :: Stm rep -> [VName]
provides = patNames . stmPat

expandUsage ::
  (Aliased rep) =>
  (Stm rep -> UT.UsageTable) ->
  ST.SymbolTable rep ->
  UT.UsageTable ->
  Stm rep ->
  UT.UsageTable
expandUsage usageInStm vtable utable stm@(Let pat aux e) =
  stmUsages <> utable
  where
    stmUsages =
      UT.expand (`ST.lookupAliases` vtable) (usageInStm stm <> usageThroughAliases)
        <> ( if any (`UT.isSize` utable) (patNames pat)
               then UT.sizeUsages (freeIn (stmAuxCerts aux) <> freeIn e)
               else mempty
           )
    usageThroughAliases =
      mconcat . mapMaybe usageThroughBindeeAliases $
        zip (patNames pat) (patAliases pat)
    usageThroughBindeeAliases (name, aliases) = do
      uses <- UT.lookup name utable
      pure . mconcat $
        map (`UT.usage` (uses `UT.withoutU` UT.presentU)) $
          namesToList aliases

-- | Whether a statement may be hoisted. The constructors are ordered by
-- strength.
data Block
  = -- | The statement may and should be hoisted when possible.
    NoBlock
  | -- | The statement legal to hoist, but worth doing only if a
    -- 'NoBlock'-hoisted statement depends on it.
    SoftBlock
  | -- | The statement may not be hoisted.
    HardBlock
  deriving (Eq, Ord, Show)

type BlockPred rep = ST.SymbolTable rep -> UT.UsageTable -> Stm rep -> Block

-- | 'HardBlock' if true, otherwise 'NoBlock'.
blockWhen :: Bool -> Block
blockWhen True = HardBlock
blockWhen False = NoBlock

neverBlocks :: BlockPred rep
neverBlocks _ _ _ = NoBlock

alwaysBlocks :: BlockPred rep
alwaysBlocks _ _ _ = HardBlock

isFalse :: Bool -> BlockPred rep
isFalse b _ _ _ = blockWhen $ not b

-- | The strongest block of the two.
orIf :: BlockPred rep -> BlockPred rep -> BlockPred rep
orIf p1 p2 body vtable need = max (p1 body vtable need) (p2 body vtable need)

-- | The weakest block of the two.
andAlso :: BlockPred rep -> BlockPred rep -> BlockPred rep
andAlso p1 p2 body vtable need = min (p1 body vtable need) (p2 body vtable need)

isConsumed :: BlockPred rep
isConsumed _ utable = blockWhen . any (`UT.isConsumed` utable) . patNames . stmPat

-- The main purpose of this rule is to avoid hoisting 'inblock' SegOps
-- out of their enclosing SegOp, *including* when those are present in
-- nested Bodies.
isOp :: BlockPred rep
isOp _ _ = blockWhen . isOpStm
  where
    isOpStm (Let _ _ Op {}) = True
    isOpStm (Let _ _ Apply {}) = False
    isOpStm (Let _ _ BasicOp {}) = False
    isOpStm (Let _ _ (Match _ cs def_body _)) =
      any (any isOpStm . bodyStms) $ def_body : map caseBody cs
    isOpStm (Let _ _ (Loop _ _ body)) =
      any isOpStm $ bodyStms body
    isOpStm (Let _ _ (WithAcc _ lam)) =
      any isOpStm $ bodyStms $ lambdaBody lam

constructBody ::
  (SimplifiableRep rep) =>
  Stms (Wise rep) ->
  Result ->
  SimpleM rep (Body (Wise rep))
constructBody stms res =
  fmap fst . runBuilder . buildBody_ $ do
    addStms stms
    pure res

blockIf ::
  (SimplifiableRep rep) =>
  BlockPred (Wise rep) ->
  Stms (Wise rep) ->
  SimpleM rep (a, UT.UsageTable) ->
  SimpleM rep (a, Stms (Wise rep), Stms (Wise rep))
blockIf block stms m = do
  rules <- asksEngineEnv envRules
  hoistStms rules block stms m

hasFree :: (ASTRep rep) => Names -> BlockPred rep
hasFree ks _ _ need = blockWhen $ ks `namesIntersect` freeIn need

isNotSafe :: (ASTRep rep) => BlockPred rep
isNotSafe _ _ = blockWhen . not . safeExp . stmExp

isConsuming :: (Aliased rep) => BlockPred rep
isConsuming _ _ = blockWhen . isUpdate . stmExp
  where
    isUpdate e = consumedInExp e /= mempty

isNotCheap :: (ASTRep rep) => BlockPred rep
isNotCheap _ _ = blockWhen . not . cheapStm

cheapStm :: (ASTRep rep) => Stm rep -> Bool
cheapStm = cheapExp . stmExp

cheapExp :: (ASTRep rep) => Exp rep -> Bool
cheapExp (BasicOp BinOp {}) = True
cheapExp (BasicOp SubExp {}) = True
cheapExp (BasicOp UnOp {}) = True
cheapExp (BasicOp CmpOp {}) = True
cheapExp (BasicOp ConvOp {}) = True
cheapExp (BasicOp Assert {}) = True
cheapExp (BasicOp Replicate {}) = False
cheapExp (BasicOp Concat {}) = False
cheapExp (BasicOp Manifest {}) = False
cheapExp Loop {} = False
cheapExp (Match _ cases defbranch _) =
  all (all cheapStm . bodyStms . caseBody) cases
    && all cheapStm (bodyStms defbranch)
cheapExp (Op op) = cheapOp op
cheapExp _ = True -- Used to be False, but
-- let's try it out.

loopInvariantStm :: (ASTRep rep) => ST.SymbolTable rep -> Stm rep -> Bool
loopInvariantStm vtable =
  allNames (`nameIn` ST.availableAtClosestLoop vtable) . freeIn

matchBlocker ::
  (SimplifiableRep rep) =>
  [SubExp] ->
  MatchDec rt ->
  SimpleM rep (BlockPred (Wise rep))
matchBlocker cond (MatchDec _ ifsort) = do
  is_alloc_fun <- asksEngineEnv $ isAllocation . envHoistBlockers
  branch_blocker <- asksEngineEnv $ blockHoistBranch . envHoistBlockers
  vtable <- askVtable
  let -- We are unwilling to hoist things that are unsafe or costly,
      -- except if they are invariant to the most enclosing loop,
      -- because in that case they will also be hoisted past that
      -- loop.
      --
      -- We also try very hard to hoist allocations or anything that
      -- contributes to memory or array size, because that will allow
      -- allocations to be hoisted.
      cond_loop_invariant =
        allNames (`nameIn` ST.availableAtClosestLoop vtable) $ freeIn cond

      desirableToHoist usage stm =
        is_alloc_fun stm
          || ( ST.loopDepth vtable > 0
                 && cond_loop_invariant
                 && ifsort /= MatchFallback
                 && loopInvariantStm vtable stm
                 -- Avoid hoisting out something that might change the
                 -- asymptotics of the program.
                 && ( all primType (patTypes (stmPat stm))
                        || (ifsort == MatchEquiv && isManifest (stmExp stm))
                    )
             )
          || ( (ifsort /= MatchFallback || safeAndCheap stm)
                 && any (`UT.isSize` usage) (patNames (stmPat stm))
                 && all primType (patTypes (stmPat stm))
             )
      -- A fallback branch may be protecting an unsafe computation, but we do
      -- want to hoist size computations out of it when they are themselves
      -- safe. This is important for hoisting the sizes of allocations.
      safeAndCheap stm = safeExp (stmExp stm) && cheapStm stm
      notDesirableToHoist _ usage stm = blockWhen $ not $ desirableToHoist usage stm

      isNotHoistableBnd _ _ = blockWhen . notHoistableBnd

      -- No matter what, we always want to hoist constants as much as
      -- possible.
      notHoistableBnd (Let _ _ (BasicOp ArrayLit {})) = False
      notHoistableBnd (Let _ _ (BasicOp SubExp {})) = False
      -- Hoist things that are free.
      notHoistableBnd (Let _ _ (BasicOp Reshape {})) = False
      notHoistableBnd (Let _ _ (BasicOp Rearrange {})) = False
      notHoistableBnd (Let _ _ (BasicOp (Index _ slice))) =
        null $ sliceDims slice
      --
      notHoistableBnd stm
        | is_alloc_fun stm = False
      notHoistableBnd _ =
        -- Hoist aggressively out of versioning branches.
        ifsort /= MatchEquiv

      isManifest (BasicOp Manifest {}) = True
      isManifest _ = False

      block =
        branch_blocker
          `orIf` ( (isNotSafe `orIf` isNotCheap `orIf` isNotHoistableBnd)
                     `andAlso` notDesirableToHoist
                 )
          `orIf` isConsuming
  pure block

-- | Simplify a single body.
simplifyBody ::
  (SimplifiableRep rep) =>
  BlockPred (Wise rep) ->
  UT.UsageTable ->
  [UT.Usages] ->
  Body (Wise rep) ->
  SimpleM rep (Stms (Wise rep), Body (Wise rep))
simplifyBody blocker usage res_usages body@(Body _ stms res) = do
  ((res', stms', hoisted), changed') <-
    collectChanged . blockIf blocker stms $ do
      (res', res_usage) <- simplifyResult res_usages res
      pure (res', res_usage <> usage)
  if changed'
    then (hoisted,) <$> constructBody stms' res'
    else pure (mempty, body)

-- | Simplify a single body.
simplifyBodyNoHoisting ::
  (SimplifiableRep rep) =>
  UT.UsageTable ->
  [UT.Usages] ->
  Body (Wise rep) ->
  SimpleM rep (Body (Wise rep))
simplifyBodyNoHoisting usage res_usages body =
  snd <$> simplifyBody (isFalse False) usage res_usages body

-- | Simplify a single 'Result'.
simplifyResult ::
  (SimplifiableRep rep) => [UT.Usages] -> Result -> SimpleM rep (Result, UT.UsageTable)
simplifyResult usages res = do
  res' <- mapM simplify res
  vtable <- askVtable
  let more_usages = mconcat $ do
        (u, Var v) <- zip usages $ map resSubExp res
        let als_usages =
              map
                (`UT.usage` (u `UT.withoutU` UT.presentU))
                (namesToList (ST.lookupAliases v vtable))
        UT.usage v u : als_usages
  pure
    ( res',
      UT.usages (freeIn res')
        <> foldMap UT.inResultUsage (namesToList (freeIn res'))
        <> more_usages
    )

isLoopResult :: Result -> UT.UsageTable
isLoopResult = mconcat . map checkForVar
  where
    checkForVar (SubExpRes _ (Var ident)) = UT.inResultUsage ident
    checkForVar _ = mempty

simplifyStms ::
  (SimplifiableRep rep) =>
  Stms (Wise rep) ->
  SimpleM rep (Stms (Wise rep))
simplifyStms stms = simplifyStmsWithUsage usage stms
  where
    -- XXX: treat everything as consumed, because when these are
    -- constants it is otherwise complicated to ensure we do not
    -- introduce more aliasing than specified by the return types.
    -- CSE has the same problem.
    all_bound = M.keys (scopeOf stms)
    usage =
      UT.usages (namesFromList all_bound)
        <> foldMap UT.consumedUsage all_bound

simplifyStmsWithUsage ::
  (SimplifiableRep rep) =>
  UT.UsageTable ->
  Stms (Wise rep) ->
  SimpleM rep (Stms (Wise rep))
simplifyStmsWithUsage usage stms = do
  ((), stms', _) <- blockIf (isFalse False) stms $ pure ((), usage)
  pure stms'

simplifyOp :: Op (Wise rep) -> SimpleM rep (Op (Wise rep), Stms (Wise rep))
simplifyOp op = do
  f <- asks $ simplifyOpS . fst
  f op

simplifyExp ::
  (SimplifiableRep rep) =>
  UT.UsageTable ->
  Pat (LetDec (Wise rep)) ->
  Exp (Wise rep) ->
  SimpleM rep (Exp (Wise rep), Stms (Wise rep))
simplifyExp usage (Pat pes) (Match ses cases defbody ifdec@(MatchDec ts ifsort)) = do
  let pes_usages = map (fromMaybe mempty . (`UT.lookup` usage) . patElemName) pes
  ses' <- mapM simplify ses
  ts' <- mapM simplify ts
  let pats = map casePat cases
  block <- matchBlocker ses ifdec
  (cases_hoisted, cases') <-
    unzip <$> zipWithM (simplifyCase block ses' pes_usages) (inits pats) cases
  (defbody_hoisted, defbody') <-
    protectCaseHoisted ifsort ses' pats [] $
      simplifyBody block usage pes_usages defbody
  pure
    ( Match ses' cases' defbody' $ MatchDec ts' ifsort,
      mconcat $ defbody_hoisted : cases_hoisted
    )
  where
    simplifyCase block ses' pes_usages prior (Case vs body) = do
      (hoisted, body') <-
        protectCaseHoisted ifsort ses' prior vs $
          simplifyBody block usage pes_usages body
      pure (hoisted, Case vs body')
simplifyExp _ _ (Loop merge form loopbody) = do
  let (params, args) = unzip merge
  params' <- mapM (traverse simplify) params
  args' <- mapM simplify args
  let merge' = zip params' args'
  (form', boundnames, wrapbody) <- case form of
    ForLoop loopvar it boundexp -> do
      boundexp' <- simplify boundexp
      let form' = ForLoop loopvar it boundexp'
      pure
        ( form',
          oneName loopvar <> fparamnames,
          bindLoopVar loopvar it boundexp' . protectLoopHoisted merge' form'
        )
    WhileLoop cond -> do
      cond' <- simplify cond
      pure
        ( WhileLoop cond',
          fparamnames,
          protectLoopHoisted merge' (WhileLoop cond')
        )
  seq_blocker <- asksEngineEnv $ blockHoistSeq . envHoistBlockers
  (loopres, loopstms, hoisted) <-
    enterLoop . consumeMerge
      $ bindMerge (zipWith withRes merge' (bodyResult loopbody)) . wrapbody
      $ blockIf
        ( hasFree boundnames
            `orIf` isConsumed
            `orIf` seq_blocker
            `orIf` notWorthHoisting
        )
        (bodyStms loopbody)
      $ do
        let params_usages =
              map
                (\p -> if consuming (paramDeclType p) then UT.consumedU else mempty)
                params'
        (res, uses) <- simplifyResult params_usages $ bodyResult loopbody
        pure (res, uses <> isLoopResult res)
  loopbody' <- constructBody loopstms loopres
  pure (Loop merge' form' loopbody', hoisted)
  where
    fparamnames =
      namesFromList (map (paramName . fst) merge)
    consumeMerge =
      localVtable $ flip (foldl' (flip ST.consume)) $ namesToList consumed_by_merge
    consumed_by_merge =
      freeIn $ map snd $ filter (consuming . paramDeclType . fst) merge
    withRes (p, x) y = (p, x, y)
simplifyExp _ _ (Op op) = do
  (op', stms) <- simplifyOp op
  pure (Op op', stms)
simplifyExp usage _ (WithAcc inputs lam) = do
  (inputs', inputs_stms) <- fmap unzip . forM inputs $ \(shape, arrs, op) -> do
    (op', op_stms) <- case op of
      Nothing ->
        pure (Nothing, mempty)
      Just (op_lam, nes) -> do
        (op_lam', op_lam_stms) <- blockMigrated (simplifyLambda mempty op_lam)
        nes' <- simplify nes
        pure (Just (op_lam', nes'), op_lam_stms)
    (,op_stms) <$> ((,,op') <$> simplify shape <*> simplify arrs)
  let noteAcc = ST.noteAccTokens (zip (map paramName (lambdaParams lam)) inputs')
  (lam', lam_stms) <-
    consumeInput inputs' $
      simplifyLambdaWith noteAcc (isFalse True) usage lam
  pure (WithAcc inputs' lam', mconcat inputs_stms <> lam_stms)
  where
    inputArrs (_, arrs, _) = arrs
    consumeInput =
      localVtable . flip (foldl' (flip ST.consume)) . concatMap inputArrs
simplifyExp _ _ e = do
  e' <- simplifyExpBase e
  pure (e', mempty)

-- | Block hoisting of 'Index' statements introduced by migration.
blockMigrated ::
  (SimplifiableRep rep) =>
  SimpleM rep (Lambda (Wise rep), Stms (Wise rep)) ->
  SimpleM rep (Lambda (Wise rep), Stms (Wise rep))
blockMigrated = local withMigrationBlocker
  where
    withMigrationBlocker (ops, env) =
      let blockers = envHoistBlockers env
          par_blocker = blockHoistPar blockers

          blocker = par_blocker `orIf` isDeviceMigrated

          blockers' = blockers {blockHoistPar = blocker}
          env' = env {envHoistBlockers = blockers'}
       in (ops, env')

-- | Statement is a scalar read from a single element array of rank one.
isDeviceMigrated :: (SimplifiableRep rep) => BlockPred (Wise rep)
isDeviceMigrated vtable _ stm
  | BasicOp (Index arr slice) <- stmExp stm,
    [DimFix idx] <- unSlice slice,
    idx == intConst Int64 0,
    Just arr_t <- ST.lookupType arr vtable,
    [size] <- arrayDims arr_t,
    size == intConst Int64 1 =
      HardBlock
  | otherwise =
      NoBlock

-- The simple nonrecursive case that we can perform without bottom-up
-- information.
simplifyExpBase :: (SimplifiableRep rep) => Exp (Wise rep) -> SimpleM rep (Exp (Wise rep))
-- Special case for simplification of commutative BinOps where we
-- arrange the operands in sorted order.  This can make expressions
-- more identical, which helps CSE.
simplifyExpBase (BasicOp (BinOp op x y))
  | commutativeBinOp op = do
      x' <- simplify x
      y' <- simplify y
      when (x' > y') changed
      pure $ BasicOp $ BinOp op (min x' y') (max x' y')
simplifyExpBase e = mapExpM hoist e
  where
    hoist =
      identityMapper
        { mapOnSubExp = simplify,
          mapOnVName = simplify,
          mapOnRetType = simplify,
          mapOnBranchType = simplify
        }

type SimplifiableRep rep =
  ( ASTRep rep,
    Simplifiable (LetDec rep),
    Simplifiable (FParamInfo rep),
    Simplifiable (LParamInfo rep),
    Simplifiable (RetType rep),
    Simplifiable (BranchType rep),
    TraverseOpBodies (Wise rep),
    CanBeWise (OpC rep),
    ST.IndexOp (Op (Wise rep)),
    IsOp (OpC rep),
    ASTConstraints (OpC rep (Wise rep)),
    AliasedOp (OpC (Wise rep)),
    RephraseOp (OpC rep),
    BuilderOps (Wise rep),
    IsOp (OpC rep)
  )

class Simplifiable e where
  simplify :: (SimplifiableRep rep) => e -> SimpleM rep e

instance (Simplifiable a, Simplifiable b) => Simplifiable (a, b) where
  simplify (x, y) = (,) <$> simplify x <*> simplify y

instance
  (Simplifiable a, Simplifiable b, Simplifiable c) =>
  Simplifiable (a, b, c)
  where
  simplify (x, y, z) = (,,) <$> simplify x <*> simplify y <*> simplify z

-- Convenient for Scatter.
instance Simplifiable Int where
  simplify = pure

instance (Simplifiable a) => Simplifiable (Maybe a) where
  simplify Nothing = pure Nothing
  simplify (Just x) = Just <$> simplify x

instance (Simplifiable a) => Simplifiable [a] where
  simplify = mapM simplify

instance Simplifiable SubExp where
  simplify (Var name) = do
    stm <- ST.lookupSubExp name <$> askVtable
    case stm of
      Just (Constant v, cs) -> do
        changed
        usedCerts cs
        pure $ Constant v
      Just (Var id', cs) -> do
        changed
        usedCerts cs
        pure $ Var id'
      _ -> pure $ Var name
  simplify (Constant v) =
    pure $ Constant v

instance Simplifiable SubExpRes where
  simplify (SubExpRes cs se) = do
    cs' <- simplify cs
    (se', se_cs) <- collectCerts $ simplify se
    pure $ SubExpRes (se_cs <> cs') se'

instance Simplifiable () where
  simplify = pure

instance Simplifiable VName where
  simplify v = do
    se <- ST.lookupSubExp v <$> askVtable
    case se of
      Just (Var v', cs) -> do
        changed
        usedCerts cs
        pure v'
      _ -> pure v

instance (Simplifiable d) => Simplifiable (ShapeBase d) where
  simplify = traverse simplify

instance Simplifiable ExtSize where
  simplify (Free se) = Free <$> simplify se
  simplify (Ext x) = pure $ Ext x

instance Simplifiable Space where
  simplify (ScalarSpace ds t) = ScalarSpace <$> simplify ds <*> pure t
  simplify s = pure s

instance Simplifiable PrimType where
  simplify = pure

instance (Simplifiable shape) => Simplifiable (TypeBase shape o) where
  simplify (Array et shape o) =
    Array <$> simplify et <*> simplify shape <*> pure o
  simplify (Acc acc ispace ts) =
    Acc <$> simplify acc <*> simplify ispace <*> simplify ts
  simplify (Mem space) =
    Mem <$> simplify space
  simplify (Prim bt) =
    pure $ Prim bt

instance (Simplifiable d) => Simplifiable (DimIndex d) where
  simplify (DimFix i) = DimFix <$> simplify i
  simplify (DimSlice i n s) = DimSlice <$> simplify i <*> simplify n <*> simplify s

instance (Simplifiable d) => Simplifiable (Slice d) where
  simplify = traverse simplify

simplifyLambda ::
  (SimplifiableRep rep, Simplifiable t) =>
  Names ->
  GLambda (Wise rep) t ->
  SimpleM rep (GLambda (Wise rep) t, Stms (Wise rep))
simplifyLambda extra_bound lam = do
  par_blocker <- asksEngineEnv $ blockHoistPar . envHoistBlockers
  simplifyLambdaMaybeHoist (par_blocker `orIf` hasFree extra_bound) mempty lam

simplifyLambdaNoHoisting ::
  (SimplifiableRep rep, Simplifiable t) =>
  GLambda (Wise rep) t ->
  SimpleM rep (GLambda (Wise rep) t)
simplifyLambdaNoHoisting lam =
  fst <$> simplifyLambdaMaybeHoist (isFalse False) mempty lam

simplifyLambdaMaybeHoist ::
  (SimplifiableRep rep, Simplifiable t) =>
  BlockPred (Wise rep) ->
  UT.UsageTable ->
  GLambda (Wise rep) t ->
  SimpleM rep (GLambda (Wise rep) t, Stms (Wise rep))
simplifyLambdaMaybeHoist = simplifyLambdaWith id

simplifyLambdaWith ::
  (SimplifiableRep rep, Simplifiable t) =>
  (ST.SymbolTable (Wise rep) -> ST.SymbolTable (Wise rep)) ->
  BlockPred (Wise rep) ->
  UT.UsageTable ->
  GLambda (Wise rep) t ->
  SimpleM rep (GLambda (Wise rep) t, Stms (Wise rep))
simplifyLambdaWith f blocked usage lam@(Lambda params rettype body) = do
  params' <- mapM (traverse simplify) params
  let paramnames = namesFromList $ boundByLambda lam
  (hoisted, body') <-
    bindLParams params' . localVtable f $
      simplifyBody
        (blocked `orIf` hasFree paramnames `orIf` isConsumed)
        usage
        (map (const mempty) rettype)
        body
  rettype' <- simplify rettype
  pure (Lambda params' rettype' body', hoisted)

instance Simplifiable Certs where
  simplify (Certs []) = pure (Certs [])
  simplify (Certs ocs) = do
    ocs' <- nubOrd . concat <$> mapM check ocs
    when (ocs' /= ocs) changed
    pure $ Certs ocs'
    where
      check v = do
        e <- ST.lookupBasicOp v <$> askVtable
        case e of
          Just (SubExp (Constant _), Certs cs) -> pure cs
          Just (SubExp (Var v'), Certs cs) -> pure $ v' : cs
          -- Some special cases that recognise that only the data dependency to
          -- the originating assert is important.
          Just (Rearrange v' _, Certs cs) -> (<> cs) <$> check v'
          Just (Reshape v' _, Certs cs) -> (<> cs) <$> check v'
          Just (Replicate _ (Var v'), Certs cs) -> (<> cs) <$> check v'
          Just (Replicate _ (Constant _), Certs cs) -> pure cs
          Just (Index v' _, Certs cs) -> (<> cs) <$> check v'
          _ -> pure [v]

simplifyFun ::
  (SimplifiableRep rep) =>
  FunDef (Wise rep) ->
  SimpleM rep (FunDef (Wise rep))
simplifyFun (FunDef entry attrs fname rettype params body) = do
  rettype' <- mapM (bitraverse simplify pure) rettype
  params' <- mapM (traverse simplify) params
  let usages = map usageFromRet rettype'
  body' <-
    bindFParams params . localVtable (ST.noteEntrySizes entry_sizes) $
      simplifyBodyNoHoisting mempty usages body
  pure $ FunDef entry attrs fname rettype' params' body'
  where
    entry_sizes
      | isJust entry = foldMap (mapMaybe subExpVar . arrayDims . paramType) params
      | otherwise = []
    aliasable Array {} = True
    aliasable _ = False
    aliasable_params =
      map snd $ filter (aliasable . paramType . fst) $ zip params [0 ..]
    aliasable_rets =
      map snd $ filter (aliasable . extTypeOf . fst . fst) $ zip rettype [0 ..]
    restricted als = any (`notElem` als)
    -- A non-Prim result is marked consumed when simplification must not
    -- introduce aliasing at that position. For arrays the 'RetAls' decide this
    -- on their own: a fresh result has empty alias sets, which is the maximally
    -- restricted case, so it needs no separate test. An accumulator is
    -- different - it carries no aliasing information at all, being linear
    -- rather than aliased - and every use of one consumes it.
    usageFromRet (t, RetAls pals rals)
      | isAcc $ extTypeOf t = UT.consumedU
      | primType $ extTypeOf t = mempty
      | restricted pals aliasable_params
          || restricted rals aliasable_rets =
          UT.consumedU
      | otherwise = mempty
