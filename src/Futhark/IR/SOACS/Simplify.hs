{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Futhark.IR.SOACS.Simplify
  ( simplifySOACS,
    simplifyLambda,
    simplifyFun,
    simplifyStms,
    simplifyConsts,
    simpleSOACS,
    simplifySOAC,
    soacRules,
    HasSOAC (..),
    simplifyKnownIterationSOAC,
    removeReplicateMapping,
    removeUnusedSOACInput,
    liftIdentityMapping,
    simplifyMapIota,
    SOACS,
    eliminate,
    eliminateWithDeps,
    eliminateByRes,
    prunePreLambdaResults,
    dedupInput,
  )
where

import Control.Monad
import Control.Monad.Identity
import Control.Monad.Reader
import Control.Monad.State
import Control.Monad.Writer
import Data.Bifunctor
import Data.Either
import Data.Foldable
import Data.Function (on)
import Data.List (partition, transpose, unzip4)
import Data.List qualified as L
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Set qualified as S
import Futhark.Analysis.Alias qualified as Alias
import Futhark.Analysis.DataDependencies
import Futhark.Analysis.SymbolTable qualified as ST
import Futhark.Analysis.UsageTable qualified as UT
import Futhark.IR.Prop.Aliases
import Futhark.IR.SOACS hiding (reshapeInner)
import Futhark.MonadFreshNames
import Futhark.Optimise.Simplify qualified as Simplify
import Futhark.Optimise.Simplify.Engine qualified as Engine
import Futhark.Optimise.Simplify.Rep
import Futhark.Optimise.Simplify.Rule
import Futhark.Optimise.Simplify.Rules
import Futhark.Optimise.Simplify.Rules.ClosedForm
import Futhark.Pass
import Futhark.Tools
import Futhark.Transform.FirstOrderTransform qualified as FOT
import Futhark.Transform.Rename
import Futhark.Util

simpleSOACS :: Simplify.SimpleOps SOACS
simpleSOACS = Simplify.bindableSimpleOps simplifySOAC

simplifySOACS :: Prog SOACS -> PassM (Prog SOACS)
simplifySOACS =
  Simplify.simplifyProg simpleSOACS soacRules Engine.noExtraHoistBlockers

simplifyFun ::
  (MonadFreshNames m) =>
  ST.SymbolTable (Wise SOACS) ->
  FunDef SOACS ->
  m (FunDef SOACS)
simplifyFun =
  Simplify.simplifyFun simpleSOACS soacRules Engine.noExtraHoistBlockers

simplifyLambda ::
  (HasScope SOACS m, MonadFreshNames m) => Lambda SOACS -> m (Lambda SOACS)
simplifyLambda =
  Simplify.simplifyLambda simpleSOACS soacRules Engine.noExtraHoistBlockers

simplifyStms ::
  (HasScope SOACS m, MonadFreshNames m) => Stms SOACS -> m (Stms SOACS)
simplifyStms stms = do
  scope <- askScope
  Simplify.simplifyStms simpleSOACS soacRules Engine.noExtraHoistBlockers scope stms

simplifyConsts ::
  (MonadFreshNames m) => Stms SOACS -> m (Stms SOACS)
simplifyConsts =
  Simplify.simplifyStms simpleSOACS soacRules Engine.noExtraHoistBlockers mempty

-- | We are willing to hoist potentially unsafe statements out of SOACs, but
-- they must be protected by adding a branch on top of them.
protectSOACHoisted ::
  (Engine.SimplifiableRep rep) =>
  SubExp ->
  Engine.SimpleM rep (a, Stms (Wise rep)) ->
  Engine.SimpleM rep (a, Stms (Wise rep))
protectSOACHoisted w m = do
  (x, stms) <- m
  ops <- asks $ Engine.protectHoistedOpS . fst
  stms' <- runBuilder_ $ do
    if not $ all (safeExp . stmExp) stms
      then do
        is_nonempty <- checkIfNonEmpty
        mapM_ (Engine.protectIf ops (not . safeExp) is_nonempty) stms
      else addStms stms
  pure (x, stms')
  where
    checkIfNonEmpty =
      letSubExp "soac_nonempty" . BasicOp $
        CmpOp (CmpSlt Int64) (intConst Int64 0) w

simplifySOACLambda ::
  (Simplify.SimplifiableRep rep, Engine.Simplifiable t) =>
  SubExp ->
  GLambda (Wise rep) t ->
  Engine.SimpleM rep (GLambda (Wise rep) t, Stms (Wise rep))
simplifySOACLambda w lam =
  protectSOACHoisted w . Engine.enterLoop . local blockSlices $
    Engine.simplifyLambda mempty lam
  where
    -- Slices are not worth hoisting out of SOACs by themselves. They are
    -- cheap, and since they are not safe, a hoisted slice must be protected
    -- by a (costly) fallback branch. However, we do hoist them when a hoisted
    -- statement depends on them, as otherwise that statement would be blocked
    -- as well, hence the soft block.
    blockSlices (ops, env) =
      let blockers = Engine.envHoistBlockers env
          blockers' =
            blockers
              { Engine.blockHoistPar =
                  Engine.blockHoistPar blockers `Engine.orIf` isSlice
              }
       in (ops, env {Engine.envHoistBlockers = blockers'})
    isSlice _ _ (Let _ _ (BasicOp (Index _ slice)))
      | not $ null $ sliceDims slice = Engine.SoftBlock
    isSlice _ _ _ = Engine.NoBlock

simplifySOAC ::
  (Simplify.SimplifiableRep rep) =>
  Simplify.SimplifyOp rep (SOAC (Wise rep))
simplifySOAC (VJP shape arr vec lam) = do
  shape' <- traverse Engine.simplify shape
  arr' <- mapM Engine.simplify arr
  vec' <- mapM Engine.simplify vec
  (lam', hoisted) <- Engine.enterLoop $ Engine.simplifyLambda mempty lam
  pure (VJP shape' arr' vec' lam', hoisted)
simplifySOAC (JVP shape arr vec lam) = do
  shape' <- traverse Engine.simplify shape
  arr' <- mapM Engine.simplify arr
  vec' <- mapM Engine.simplify vec
  (lam', hoisted) <- Engine.enterLoop $ Engine.simplifyLambda mempty lam
  pure (JVP shape' arr' vec' lam', hoisted)
simplifySOAC (WithVJP args lam lam_adj) = do
  args' <- mapM Engine.simplify args
  (lam', hoisted) <- Engine.simplifyLambda mempty lam
  (lam_adj', hoisted_adj) <- Engine.simplifyLambda mempty lam_adj
  pure (WithVJP args' lam' lam_adj', hoisted <> hoisted_adj)
simplifySOAC (FlatMap w arrs lam) = do
  w' <- Engine.simplify w
  arrs' <- mapM Engine.simplify arrs
  (lam', hoisted_lam) <- simplifySOACLambda w lam
  pure (FlatMap w' arrs' lam', hoisted_lam)
simplifySOAC (Stream w arr nes lam) = do
  w' <- Engine.simplify w
  nes' <- mapM Engine.simplify nes
  arr' <- mapM Engine.simplify arr
  (lam', lam_hoisted) <- simplifySOACLambda w lam
  pure (Stream w' arr' nes' lam', lam_hoisted)
simplifySOAC (Hist w imgs ops lam) = do
  w' <- Engine.simplify w
  (ops', hoisted) <- fmap unzip $
    forM ops $ \(HistOp dests_w rf dests nes op) -> do
      dests_w' <- Engine.simplify dests_w
      rf' <- Engine.simplify rf
      dests' <- Engine.simplify dests
      nes' <- mapM Engine.simplify nes
      (op', hoisted) <- simplifySOACLambda w op
      pure (HistOp dests_w' rf' dests' nes' op', hoisted)
  imgs' <- mapM Engine.simplify imgs
  (lam', lam_hoisted) <- simplifySOACLambda w lam
  pure (Hist w' imgs' ops' lam', mconcat hoisted <> lam_hoisted)
simplifySOAC (Screma w arrs (ScremaForm map_lam scans reds post_lam)) = do
  (scans', scans_hoisted) <- mapAndUnzipM simplifyScan scans
  (reds', reds_hoisted) <- mapAndUnzipM simplifyReduce reds
  (map_lam', map_lam_hoisted) <- simplifySOACLambda w map_lam
  (post_lam', post_lam_hoisted) <- simplifySOACLambda w post_lam

  (,)
    <$> ( Screma
            <$> Engine.simplify w
            <*> Engine.simplify arrs
            <*> pure (ScremaForm map_lam' scans' reds' post_lam')
        )
    <*> pure (mconcat scans_hoisted <> mconcat reds_hoisted <> map_lam_hoisted <> post_lam_hoisted)

simplifyScan ::
  (Simplify.SimplifiableRep rep) =>
  Simplify.SimplifyOp rep (Scan (Wise rep))
simplifyScan (Scan lam nes) = do
  (lam', hoisted) <- Engine.enterLoop $ Engine.simplifyLambda mempty lam
  nes' <- Engine.simplify nes
  pure (Scan lam' nes', hoisted)

simplifyReduce ::
  (Simplify.SimplifiableRep rep) =>
  Simplify.SimplifyOp rep (Reduce (Wise rep))
simplifyReduce (Reduce comm lam nes) = do
  (lam', hoisted) <- Engine.enterLoop $ Engine.simplifyLambda mempty lam
  nes' <- Engine.simplify nes
  pure (Reduce comm lam' nes', hoisted)

instance BuilderOps (Wise SOACS)

instance TraverseOpBodies (Wise SOACS) where
  traverseOpBodies = traverseSOACBodies

fixLambdaParams ::
  (MonadBuilder m, Buildable (Rep m), BuilderOps (Rep m)) =>
  Lambda (Rep m) ->
  [Maybe SubExp] ->
  m (Lambda (Rep m))
fixLambdaParams lam fixes = do
  body <- runBodyBuilder $
    localScope (scopeOfLParams $ lambdaParams lam) $ do
      zipWithM_ maybeFix (lambdaParams lam) fixes'
      bodyBind $ lambdaBody lam
  pure
    lam
      { lambdaBody = body,
        lambdaParams =
          map fst $
            filter (isNothing . snd) $
              zip (lambdaParams lam) fixes'
      }
  where
    fixes' = fixes ++ repeat Nothing
    maybeFix p (Just x) = letBindNames [paramName p] $ BasicOp $ SubExp x
    maybeFix _ Nothing = pure ()

removeLambdaResults :: (Buildable rep) => [Bool] -> Lambda rep -> Lambda rep
removeLambdaResults keep lam =
  lam
    { lambdaBody = lam_body',
      lambdaReturnType = ret
    }
  where
    keep' :: [a] -> [a]
    keep' = map snd . filter fst . zip (keep ++ repeat True)
    lam_body = lambdaBody lam
    lam_body' = mkBody (bodyStms lam_body) (keep' $ bodyResult lam_body)
    ret = keep' $ lambdaReturnType lam

{-# NOINLINE soacRules #-}
soacRules :: RuleBook (Wise SOACS)
soacRules = standardRules <> ruleBook topDownRules bottomUpRules

-- | Does this rep contain 'SOAC's in its t'Op's?  A rep must be an
-- instance of this class for the simplification rules to work.
class HasSOAC rep where
  asSOAC :: Op rep -> Maybe (SOAC rep)
  soacOp :: SOAC rep -> Op rep

instance HasSOAC (Wise SOACS) where
  asSOAC = Just
  soacOp = id

topDownRules :: [TopDownRule (Wise SOACS)]
topDownRules =
  [ RuleOp hoistCerts,
    RuleOp removeReplicateMapping,
    RuleOp removeUnusedSOACInput,
    RuleOp simplifyClosedFormReduce,
    RuleOp simplifyKnownIterationSOAC,
    RuleOp liftIdentityMapping,
    RuleOp removeDuplicateMapOutput,
    RuleOp fuseConcatScatter,
    RuleOp simplifyMapIota,
    RuleOp moveTransformToInput,
    RuleOp moveTransformToOutput,
    RuleOp removeUnusedPreLamResult,
    RuleOp removeDeadScan,
    RuleOp removeDuplicateInput
  ]

bottomUpRules :: [BottomUpRule (Wise SOACS)]
bottomUpRules =
  [ RuleOp removeDeadResult,
    RuleOp removeDeadReduction,
    RuleBasicOp removeUnnecessaryCopy,
    RuleOp liftIdentityStreaming,
    RuleOp mapOpToOp
  ]

-- Any certificates attached to a trivial Stm in the body might as
-- well be applied to the SOAC itself.
hoistCerts :: TopDownRuleOp (Wise SOACS)
hoistCerts vtable pat aux soac
  | (soac', hoisted) <- runState (mapSOACM mapper soac) mempty,
    hoisted /= mempty =
      Simplify $ auxing aux $ certifying hoisted $ letBind pat $ Op soac'
  where
    mapper = identitySOACMapper {mapOnSOACLambda = onLambda}
    onLambda lam = do
      stms' <- mapM onStm $ bodyStms $ lambdaBody lam
      pure
        lam
          { lambdaBody =
              mkBody stms' $ bodyResult $ lambdaBody lam
          }
    onStm (Let se_pat se_aux (BasicOp (SubExp se))) = do
      let (invariant, variant) =
            partition (`ST.elem` vtable) $
              unCerts $
                stmAuxCerts se_aux
          se_aux' = se_aux {stmAuxCerts = Certs variant}
      modify (Certs invariant <>)
      pure $ Let se_pat se_aux' $ BasicOp $ SubExp se
    onStm stm = pure stm
hoistCerts _ _ _ _ =
  Skip

liftIdentityMapping ::
  forall rep.
  (Buildable rep, BuilderOps rep, HasSOAC rep) =>
  TopDownRuleOp rep
liftIdentityMapping _ pat aux op
  | Just (Screma w arrs form :: SOAC rep) <- asSOAC op,
    Just fun <- isMapSOAC form = do
      let inputMap = M.fromList $ zip (map paramName $ lambdaParams fun) arrs
          free = freeIn $ lambdaBody fun
          rettype = lambdaReturnType fun
          ses = bodyResult $ lambdaBody fun

          freeOrConst (Var v) = v `nameIn` free
          freeOrConst Constant {} = True

          checkInvariance (outId, SubExpRes cs (Var v), _) (invariant, mapresult, rettype')
            | all (`nameIn` free) (unCerts cs),
              Just inp <- M.lookup v inputMap =
                ( (Pat [outId], e inp) : invariant,
                  mapresult,
                  rettype'
                )
            where
              e inp = case patElemType outId of
                Acc {} -> BasicOp $ SubExp $ Var inp
                _ -> BasicOp (Replicate mempty (Var inp))
          checkInvariance (outId, SubExpRes cs e, t) (invariant, mapresult, rettype')
            | all (`nameIn` free) (unCerts cs),
              freeOrConst e =
                ( (Pat [outId], BasicOp $ Replicate (Shape [w]) e) : invariant,
                  mapresult,
                  rettype'
                )
            | otherwise =
                ( invariant,
                  (outId, e) : mapresult,
                  t : rettype'
                )

      case foldr checkInvariance ([], [], []) $
        zip3 (patElems pat) ses rettype of
        ([], _, _) -> Skip
        (invariant, mapresult, rettype') -> Simplify $ do
          let (pat', ses') = unzip mapresult
              fun' =
                fun
                  { lambdaBody = mkBody (bodyStms (lambdaBody fun)) (subExpsRes ses'),
                    lambdaReturnType = rettype'
                  }
          auxing aux $ do
            mapM_ (uncurry letBind) invariant
            letBindNames (map patElemName pat') . Op . soacOp . Screma w arrs
              =<< mapSOAC fun'
liftIdentityMapping _ _ _ _ = Skip

liftIdentityStreaming :: BottomUpRuleOp (Wise SOACS)
liftIdentityStreaming _ (Pat pes) aux (Stream w arrs nes lam)
  | (variant_map, invariant_map) <-
      partitionEithers $ map isInvariantRes $ zip3 map_ts map_pes map_res,
    not $ null invariant_map = Simplify $ do
      forM_ invariant_map $ \(pe, arr) ->
        letBind (Pat [pe]) $ BasicOp $ Replicate mempty $ Var arr

      let (variant_map_ts, variant_map_pes, variant_map_res) = unzip3 variant_map
          lam' =
            lam
              { lambdaBody = mkBody (bodyStms (lambdaBody lam)) (fold_res ++ variant_map_res),
                lambdaReturnType = fold_ts ++ variant_map_ts
              }

      auxing aux . letBind (Pat $ fold_pes ++ variant_map_pes) . Op $
        Stream w arrs nes lam'
  where
    num_folds = length nes
    (fold_pes, map_pes) = splitAt num_folds pes
    (fold_ts, map_ts) = splitAt num_folds $ lambdaReturnType lam
    lam_res = bodyResult $ lambdaBody lam
    (fold_res, map_res) = splitAt num_folds lam_res
    params_to_arrs = zip (map paramName $ drop (1 + num_folds) $ lambdaParams lam) arrs

    isInvariantRes (_, pe, SubExpRes _ (Var v))
      | not $ isAcc $ patElemType pe,
        Just arr <- lookup v params_to_arrs =
          Right (pe, arr)
    isInvariantRes x =
      Left x
liftIdentityStreaming _ _ _ _ = Skip

-- | Remove all arguments to the map that are simply replicates.
-- These can be turned into free variables instead.
removeReplicateMapping ::
  (Aliased rep, Buildable rep, BuilderOps rep, HasSOAC rep) =>
  TopDownRuleOp rep
removeReplicateMapping vtable pat aux op
  | Just (Screma w arrs form) <- asSOAC op,
    Just fun <- isMapSOAC form,
    Just (stms, fun', arrs') <- removeReplicateInput vtable fun arrs = Simplify $ do
      forM_ stms $ \(vs, cs, e) -> certifying cs $ letBindNames vs e
      auxing aux . letBind pat . Op . soacOp . Screma w arrs'
        =<< mapSOAC fun'
removeReplicateMapping _ _ _ _ = Skip

removeReplicateInput ::
  (Aliased rep) =>
  ST.SymbolTable rep ->
  Lambda rep ->
  [VName] ->
  Maybe
    ( [([VName], Certs, Exp rep)],
      Lambda rep,
      [VName]
    )
removeReplicateInput vtable fun arrs
  | not $ null parameterBnds = do
      let (arr_params', arrs') = unzip params_and_arrs
          fun' = fun {lambdaParams = acc_params <> arr_params'}
      pure (parameterBnds, fun', arrs')
  | otherwise = Nothing
  where
    params = lambdaParams fun
    (acc_params, arr_params) =
      splitAt (length params - length arrs) params
    (params_and_arrs, parameterBnds) =
      partitionEithers $ zipWith isReplicateAndNotConsumed arr_params arrs

    isReplicateAndNotConsumed p v
      | Just (BasicOp (Replicate (Shape (_ : ds)) e), v_cs) <-
          ST.lookupExp v vtable,
        ST.subExpAvailable e vtable,
        paramName p `notNameIn` consumedByLambda fun =
          Right
            ( [paramName p],
              v_cs,
              case ds of
                [] -> BasicOp $ SubExp e
                _ -> BasicOp $ Replicate (Shape ds) e
            )
      | otherwise =
          Left (p, v)

-- | Remove inputs that are not used inside the SOAC.
removeUnusedSOACInput ::
  forall rep.
  (Aliased rep, Buildable rep, BuilderOps rep, HasSOAC rep) =>
  TopDownRuleOp rep
removeUnusedSOACInput _ pat aux op
  | Just (Screma w arrs form :: SOAC rep) <- asSOAC op,
    ScremaForm map_lam scan reduce post_lam <- form,
    Just (used_arrs, map_lam') <- remove map_lam arrs =
      Simplify . auxing aux . letBind pat . Op $
        soacOp (Screma w used_arrs (ScremaForm map_lam' scan reduce post_lam))
  | Just (Hist w arrs ops map_lam :: SOAC rep) <- asSOAC op,
    Just (used_arrs, map_lam') <- remove map_lam arrs =
      Simplify . auxing aux . letBind pat . Op $
        soacOp (Hist w used_arrs ops map_lam')
  where
    used_in_body map_lam = freeIn $ lambdaBody map_lam
    usedInput map_lam (param, _) = paramName param `nameIn` used_in_body map_lam
    remove map_lam arrs =
      let (used, unused) = partition (usedInput map_lam) (zip (lambdaParams map_lam) arrs)
          (used_params, used_arrs) = unzip used
          map_lam' = map_lam {lambdaParams = used_params}
       in if null unused then Nothing else Just (used_arrs, map_lam')
removeUnusedSOACInput _ _ _ _ = Skip

removeDeadResult :: BottomUpRuleOp (Wise SOACS)
removeDeadResult (_, used) (Pat pes) aux (Screma w arrs (ScremaForm lam scans reds post_lam))
  | (red_pes, post_pes) <- splitAt (redResults reds) pes,
    not $ null post_pes =
      let res = bodyResult $ lambdaBody post_lam
          ts = lambdaReturnType post_lam
          isUsed (bindee, _, _) = (`UT.used` used) $ patElemName bindee
          (post_pes', res', ts') =
            unzip3 $ filter isUsed $ zip3 post_pes res ts
          post_lam' =
            post_lam
              { lambdaBody = mkBody (bodyStms (lambdaBody post_lam)) res',
                lambdaReturnType = ts'
              }
       in if post_pes /= post_pes'
            then
              -- It is possible that we produce a Screma here that has a
              -- non-identity post_lam, but that will be cleaned up by
              -- removeUnusedPreLamResult.
              Simplify . auxing aux $
                letBind (Pat $ red_pes <> post_pes') . Op $
                  Screma w arrs (ScremaForm lam scans reds post_lam')
            else Skip
removeDeadResult _ _ _ _ = Skip

-- | If we have pre-lambda result that is passed to the post-lambda, but not
-- actually used for anything in the post-lambda, then get rid of it.
removeUnusedPreLamResult :: TopDownRuleOp (Wise SOACS)
removeUnusedPreLamResult _ pat aux (Screma w arrs (ScremaForm pre_lam scans reds post_lam))
  | not $ and used_mask = Simplify $ do
      let pre_lam_new_res =
            keep
              (replicate num_scanred_results True ++ used_mask)
              (bodyResult (lambdaBody pre_lam))
          pre_lam_new_ts =
            keep
              (replicate num_scanred_results True ++ used_mask)
              (lambdaReturnType pre_lam)
          pre_lam' =
            pre_lam
              { lambdaBody = mkBody (bodyStms (lambdaBody pre_lam)) pre_lam_new_res,
                lambdaReturnType = pre_lam_new_ts
              }
          post_lam' =
            post_lam
              { lambdaParams =
                  keep
                    (replicate (scanResults scans) True ++ used_mask)
                    (lambdaParams post_lam)
              }
      auxing aux . letBind pat $
        Op (Screma w arrs $ ScremaForm pre_lam' scans reds post_lam')
  where
    keep mask xs = map snd $ filter fst $ zip mask xs
    num_scanred_results = scanResults scans + redResults reds
    -- This mask covers only the results/parameters directly passed from prelam
    -- to postlam.
    used_mask =
      map
        ((`nameIn` freeIn (lambdaBody post_lam)) . paramName)
        (drop (scanResults scans) (lambdaParams post_lam))
removeUnusedPreLamResult _ _ _ _ = Skip

removeDuplicateMapOutput :: TopDownRuleOp (Wise SOACS)
removeDuplicateMapOutput _ (Pat pes) aux (Screma w arrs form)
  | Just fun <- isMapSOAC form =
      let ses = bodyResult $ lambdaBody fun
          ts = lambdaReturnType fun
          ses_ts_pes = zip3 ses ts pes
          (ses_ts_pes', copies) =
            foldl checkForDuplicates (mempty, mempty) ses_ts_pes
       in if null copies
            then Skip
            else Simplify $ do
              let (ses', ts', pes') = unzip3 ses_ts_pes'
                  fun' =
                    fun
                      { lambdaBody = mkBody (bodyStms (lambdaBody fun)) ses',
                        lambdaReturnType = ts'
                      }
              auxing aux $ do
                letBind (Pat pes') . Op . Screma w arrs =<< mapSOAC fun'
                forM_ copies $ \(from, to) ->
                  letBind (Pat [to]) $ BasicOp $ Replicate mempty $ Var $ patElemName from
  where
    checkForDuplicates (res_ts_pes', copies) (res, t, pe)
      | Just (res_ts_pes'', pe') <- findUpdate f res_ts_pes' =
          -- This result has been returned before, producing the array pe'.
          -- However, union the certificates of the results.
          (res_ts_pes'', (pe', pe) : copies)
      | otherwise =
          (res_ts_pes' ++ [(res, t, pe)], copies)
      where
        f (x_res, x_t, x_pe)
          | resSubExp x_res == resSubExp res =
              Just
                ( (x_res {resCerts = resCerts x_res <> resCerts res}, x_t, x_pe),
                  x_pe
                )
          | otherwise = Nothing
removeDuplicateMapOutput _ _ _ _ = Skip

removeDuplicateInput :: TopDownRuleOp (Wise SOACS)
removeDuplicateInput _ pat aux (Screma w arrs form)
  | length arrs /= length (nubOrd arrs) = Simplify $ do
      let (new_arrs, new_form) = dedupInput arrs form
      auxing aux
        . letBind pat
        . Op
        . Screma w new_arrs
        $ new_form
  | otherwise = Skip
removeDuplicateInput _ _ _ _ = Skip

reshapeInner :: SubExp -> NewShape SubExp -> NewShape SubExp
reshapeInner w new_shape =
  reshapeCoerce outer <> newshapeInner outer new_shape
  where
    outer = Shape [w]

-- Mapping some operations becomes an extension of that operation.
mapOpToOp :: BottomUpRuleOp (Wise SOACS)
mapOpToOp (_, used) pat aux1 e
  | Just (map_pe, cs, w, BasicOp (Reshape reshape_arr newshape), [p], [arr]) <-
      isMapWithOp pat e,
    paramName p == reshape_arr,
    not $ UT.isConsumed (patElemName map_pe) used = Simplify $ do
      certifying (stmAuxCerts aux1 <> cs) . letBind pat . BasicOp $
        Reshape arr (reshapeInner w newshape)
  | Just (_, cs, _, BasicOp (Concat d (arr :| arrs) dw), ps, outer_arr : outer_arrs) <-
      isMapWithOp pat e,
    (arr : arrs) == map paramName ps =
      Simplify . certifying (stmAuxCerts aux1 <> cs) . letBind pat . BasicOp $
        Concat (d + 1) (outer_arr :| outer_arrs) dw
  | Just
      (map_pe, cs, _, BasicOp (Rearrange rearrange_arr perm), [p], [arr]) <-
      isMapWithOp pat e,
    paramName p == rearrange_arr,
    not $ UT.isConsumed (patElemName map_pe) used =
      Simplify . certifying (stmAuxCerts aux1 <> cs) . letBind pat . BasicOp $
        Rearrange arr (0 : map (1 +) perm)
mapOpToOp _ _ _ _ = Skip

isMapWithOp ::
  Pat dec ->
  SOAC (Wise SOACS) ->
  Maybe
    ( PatElem dec,
      Certs,
      SubExp,
      Exp (Wise SOACS),
      [Param Type],
      [VName]
    )
isMapWithOp pat e
  | Pat [map_pe] <- pat,
    Screma w arrs form <- e,
    Just map_lam <- isMapSOAC form,
    [Let (Pat [pe]) aux2 e'] <- stmsToList $ bodyStms $ lambdaBody map_lam,
    [SubExpRes _ (Var r)] <- bodyResult $ lambdaBody map_lam,
    r == patElemName pe =
      Just (map_pe, stmAuxCerts aux2, w, e', lambdaParams map_lam, arrs)
  | otherwise = Nothing

-- Shared checks for removeDeadReduction/removeDeadScan.
deadRedScanCheck ::
  (p -> Bool) ->
  Lambda (Wise SOACS) ->
  [SubExp] ->
  [p] ->
  ([p], [p], [SubExp], [Bool])
deadRedScanCheck needed oplam nes postlam_params =
  let (postlam_scanparams, postlam_mapparams) =
        splitAt (length nes) postlam_params
      oplam_deps = dataDependencies $ lambdaBody oplam
      oplam_res = bodyResult $ lambdaBody oplam
      oplam_params = lambdaParams oplam
      (oplam_xparams, oplam_yparams) =
        splitAt (length nes) oplam_params
      used_in_postlam =
        map snd $
          filter (needed . fst) $
            zip postlam_scanparams oplam_params
      necessary =
        findNecessaryForReturned
          (`elem` used_in_postlam)
          (zip oplam_params $ oplam_res <> oplam_res)
          oplam_deps
      alive_mask =
        zipWith
          (||)
          (map ((`nameIn` necessary) . paramName) oplam_xparams)
          (map ((`nameIn` necessary) . paramName) oplam_yparams)
      (used_postlam_scanparams, used_nes) =
        unzip . map snd . filter fst $ zip alive_mask $ zip postlam_scanparams nes
   in (used_postlam_scanparams, postlam_mapparams, used_nes, alive_mask)

-- | Some of the results of a reduction (or really: Redomap) may be
-- dead.  We remove them here.  The trick is that we need to look at
-- the data dependencies to see that the "dead" result is not
-- actually used for computing one of the live ones.
removeDeadReduction :: BottomUpRuleOp (Wise SOACS)
removeDeadReduction (_, used) pat aux (Screma w arrs form)
  | Just ([Reduce comm redlam nes], maplam) <- isRedomapSOAC form,
    not $ all (`UT.used` used) $ patNames pat, -- Quick/cheap check
    (used_red_pes, map_pes, used_nes, alive_mask) <-
      deadRedScanCheck ((`UT.used` used) . patElemName) redlam nes (patElems pat),
    used_nes /= nes = Simplify $ do
      let fixDeadToNeutral lives ne = if lives then Nothing else Just ne
          dead_fix = zipWith fixDeadToNeutral alive_mask nes

      let maplam' = removeLambdaResults alive_mask maplam
      redlam' <-
        removeLambdaResults alive_mask
          <$> fixLambdaParams redlam (dead_fix ++ dead_fix)

      auxing aux
        . letBind (Pat $ used_red_pes ++ map_pes)
        . Op
        . Screma w arrs
        =<< redomapSOAC [Reduce comm redlam' used_nes] maplam'
removeDeadReduction _ _ _ _ = Skip

{-# NOINLINE removeDeadScan #-}
removeDeadScan :: TopDownRuleOp (Wise SOACS)
removeDeadScan _ pat aux (Screma w arrs form)
  | ScremaForm prelam [Scan scanlam nes] [] postlam <- form,
    -- Quick/cheap check
    not $ all ((`nameIn` freeIn postlam) . paramName) (lambdaParams postlam),
    let used = (`nameIn` freeIn (lambdaBody postlam)) . paramName,
    (used_postlam_scanparams, postlam_mapparams, used_nes, alive_mask) <-
      deadRedScanCheck used scanlam nes (lambdaParams postlam),
    used_nes /= nes = Simplify $ do
      let fixDeadToNeutral lives ne = if lives then Nothing else Just ne
          dead_fix = zipWith fixDeadToNeutral alive_mask nes

      let prelam' = removeLambdaResults alive_mask prelam
      scanlam' <-
        removeLambdaResults alive_mask
          <$> fixLambdaParams scanlam (dead_fix ++ dead_fix)

      postlam' <-
        runLambdaBuilder (used_postlam_scanparams <> postlam_mapparams) $
          bodyBind (lambdaBody postlam)

      auxing aux
        . letBind pat
        . Op
        . Screma w arrs
        $ ScremaForm prelam' [Scan scanlam' used_nes] [] postlam'
removeDeadScan _ _ _ _ = Skip

{-# NOINLINE fuseConcatScatter #-}
fuseConcatScatter :: TopDownRuleOp (Wise SOACS)
fuseConcatScatter vtable pat aux (Screma _ arrs form)
  | Just lam <- isMapSOAC form,
    all isAcc $ lambdaReturnType lam,
    Just (accs, (ws@(w' : _), ps, xss, css)) <-
      second unzip4 . partitionEithers
        <$> mapM isConcatOrAcc (zip (lambdaParams lam) arrs),
    xivs <- transpose xss,
    all (w' ==) ws = Simplify $ auxing aux $ certifying (mconcat css) $ do
      -- r is the amount of arrays being concatenated.
      let r = length xivs
          num_accs = length accs
      lams <- replicateM r (renameLambda lam {lambdaParams = map fst accs <> ps})
      let acc_params = map fst accs
          input_params = concatMap (drop num_accs . lambdaParams) lams
      lam' <-
        mkLambda (acc_params <> input_params) $
          subExpsRes <$> recurse (map (Var . paramName) acc_params) lams
      letBind pat . Op . Screma w' (map snd accs <> concat xivs)
        =<< mapSOAC lam'
  where
    recurse accs [] = pure accs
    recurse accs (lam : lams) = do
      -- We know that the accumulators are the first params and that the rest are
      -- already bound.
      forM_ (zip accs (lambdaParams lam)) $ \(acc, p) ->
        letBindNames [paramName p] $ BasicOp $ SubExp acc
      accs' <- map resSubExp <$> bodyBind (lambdaBody lam)
      recurse accs' lams

    sizeOf :: VName -> Maybe SubExp
    sizeOf x = arraySize 0 . typeOf <$> ST.lookup x vtable
    isConcatOrAcc (p@(Param _ _ Acc {}), v) =
      pure (Left (p, v))
    isConcatOrAcc (p, v) = case ST.lookupExp v vtable of
      Just (BasicOp (Concat 0 (x :| ys) _), cs) -> do
        x_w <- sizeOf x
        y_ws <- mapM sizeOf ys
        guard $ all (x_w ==) y_ws
        guard $ all (`ST.available` vtable) (x : ys)
        pure (Right (x_w, p, x : ys, cs))
      Just (BasicOp (Reshape arr newshape), cs)
        | ReshapeCoerce <- reshapeKind newshape -> do
            Right (a, _, b, cs') <- isConcatOrAcc (p, arr)
            pure (Right (a, p, b, cs <> cs'))
      _ -> Nothing
fuseConcatScatter _ _ _ _ = Skip

simplifyClosedFormReduce :: TopDownRuleOp (Wise SOACS)
simplifyClosedFormReduce _ pat _ (Screma (Constant w) _ form)
  | Just nes <- concatMap redNeutral . fst <$> isRedomapSOAC form,
    zeroIsh w =
      Simplify . forM_ (zip (patElems pat) nes) $ \(pe, ne) ->
        letBindNames [patElemName pe] . BasicOp $
          case patElemType pe of
            Array {} -> Replicate mempty ne
            _ -> SubExp ne
simplifyClosedFormReduce vtable pat _ (Screma _ arrs form)
  | Just [Reduce _ red_fun nes] <- isReduceSOAC form =
      Simplify $ foldClosedForm (`ST.lookupExp` vtable) pat red_fun nes arrs
simplifyClosedFormReduce _ _ _ _ = Skip

-- For now we just remove singleton SOACs and those with unroll attributes.
simplifyKnownIterationSOAC ::
  (Buildable rep, BuilderOps rep, HasSOAC rep, Alias.AliasableRep rep) =>
  TopDownRuleOp rep
simplifyKnownIterationSOAC _ pat aux op
  | Just (Screma (Constant k) arrs (ScremaForm map_lam scans reds post_lam)) <- asSOAC op,
    oneIsh k = Simplify $ certifying (stmAuxCerts aux) $ do
      let (Reduce _ red_lam red_nes) = singleReduce reds
          (Scan scan_lam scan_nes) = singleScan scans
          (red_pes, post_pes) =
            splitAt (length red_nes) $ patElems pat
          bindMapParam p a = do
            a_t <- lookupType a
            letBindNames [paramName p] . BasicOp $
              if isAcc a_t
                then SubExp $ Var a
                else Index a $ fullSlice a_t [DimFix $ constant (0 :: Int64)]
          bindArrayResult pe (SubExpRes cs se) =
            certifying cs . letBindNames [patElemName pe] $
              BasicOp $
                ArrayLit [se] $
                  rowType $
                    patElemType pe
          bindResult name (SubExpRes cs se) =
            certifying cs $ letBindNames [name] $ BasicOp $ SubExp se
          bindRedResult pe (SubExpRes cs se) =
            certifying cs . letBindNames [patElemName pe] . BasicOp $
              case patElemType pe of
                Array {} -> Replicate mempty se
                _ -> SubExp se

      zipWithM_ bindMapParam (lambdaParams map_lam) arrs
      (to_scan, to_red, map_res) <-
        splitAt3 (length scan_nes) (length red_nes)
          <$> bodyBind (lambdaBody map_lam)
      scan_res <- eLambda scan_lam $ map eSubExp $ scan_nes ++ map resSubExp to_scan
      red_res <- eLambda red_lam $ map eSubExp $ red_nes ++ map resSubExp to_red

      zipWithM_ bindRedResult red_pes red_res

      let par_names = paramName <$> lambdaParams post_lam
      zipWithM_ bindResult par_names (scan_res <> map_res)

      zipWithM_ bindArrayResult post_pes =<< bodyBind (lambdaBody post_lam)
simplifyKnownIterationSOAC _ pat _ op
  | Just (Stream (Constant k) arrs nes fold_lam) <- asSOAC op,
    oneIsh k = Simplify $ do
      let (chunk_param, acc_params, slice_params) =
            partitionChunkedFoldParameters (length nes) (lambdaParams fold_lam)

      letBindNames [paramName chunk_param] $
        BasicOp $
          SubExp $
            intConst Int64 1

      forM_ (zip acc_params nes) $ \(p, ne) ->
        letBindNames [paramName p] $ BasicOp $ SubExp ne

      forM_ (zip slice_params arrs) $ \(p, arr) ->
        letBindNames [paramName p] $ BasicOp $ SubExp $ Var arr

      res <- bodyBind $ lambdaBody fold_lam

      forM_ (zip (patNames pat) res) $ \(v, SubExpRes cs se) ->
        certifying cs $ letBindNames [v] $ BasicOp $ SubExp se
--
simplifyKnownIterationSOAC _ pat aux op
  | Just (Screma w arrs form) <- asSOAC op,
    Constant (IntValue (Int64Value k)) <- w,
    "unroll" `inAttrs` stmAuxAttrs aux =
      -- We unroll maps over non-accumulators in a more direct way, and pass
      -- everything else on to general sequentialisation.
      case isMapSOAC form of
        Just map_lam | not $ any isAcc $ lambdaReturnType map_lam -> Simplify $ do
          arrs_elems <- fmap transpose . forM [0 .. k - 1] $ \i -> do
            map_lam' <- renameLambda map_lam
            eLambda map_lam' $ map (`eIndex` [eSubExp (constant i)]) arrs
          forM_ (zip3 (patNames pat) arrs_elems (lambdaReturnType map_lam)) $
            \(v, arr_elems, t) ->
              certifying (mconcat (map resCerts arr_elems)) $
                letBindNames [v] . BasicOp $
                  ArrayLit (map resSubExp arr_elems) t
        _ ->
          Simplify . auxing aux $ FOT.transformScrema pat w arrs form
--
simplifyKnownIterationSOAC _ _ _ _ = Skip

data ArrayOp
  = ArrayIndexing Certs VName (Slice SubExp)
  | ArrayRearrange Certs VName [Int]
  | ArrayReshape Certs VName (NewShape SubExp)
  | ArrayCopy Certs VName
  | -- | Never constructed.
    ArrayVar Certs VName
  deriving (Eq, Ord, Show)

arrayOpArr :: ArrayOp -> VName
arrayOpArr (ArrayIndexing _ arr _) = arr
arrayOpArr (ArrayRearrange _ arr _) = arr
arrayOpArr (ArrayReshape _ arr _) = arr
arrayOpArr (ArrayCopy _ arr) = arr
arrayOpArr (ArrayVar _ arr) = arr

arrayOpCerts :: ArrayOp -> Certs
arrayOpCerts (ArrayIndexing cs _ _) = cs
arrayOpCerts (ArrayRearrange cs _ _) = cs
arrayOpCerts (ArrayReshape cs _ _) = cs
arrayOpCerts (ArrayCopy cs _) = cs
arrayOpCerts (ArrayVar cs _) = cs

isArrayOp :: Certs -> Exp rep -> Maybe ArrayOp
isArrayOp cs (BasicOp (Index arr slice)) =
  Just $ ArrayIndexing cs arr slice
isArrayOp cs (BasicOp (Rearrange arr perm)) =
  Just $ ArrayRearrange cs arr perm
isArrayOp cs (BasicOp (Reshape arr new_shape)) =
  Just $ ArrayReshape cs arr new_shape
isArrayOp cs (BasicOp (Replicate (Shape []) (Var arr))) =
  Just $ ArrayCopy cs arr
isArrayOp _ _ =
  Nothing

fromArrayOp :: ArrayOp -> (Certs, Exp rep)
fromArrayOp (ArrayIndexing cs arr slice) = (cs, BasicOp $ Index arr slice)
fromArrayOp (ArrayRearrange cs arr perm) = (cs, BasicOp $ Rearrange arr perm)
fromArrayOp (ArrayReshape cs arr new_shape) = (cs, BasicOp $ Reshape arr new_shape)
fromArrayOp (ArrayCopy cs arr) = (cs, BasicOp $ Replicate mempty $ Var arr)
fromArrayOp (ArrayVar cs arr) = (cs, BasicOp $ SubExp $ Var arr)

arrayOps ::
  forall rep.
  (Buildable rep, HasSOAC rep) =>
  Certs ->
  Body rep ->
  S.Set (Pat (LetDec rep), ArrayOp)
arrayOps cs = mconcat . map onStm . stmsToList . bodyStms
  where
    -- It is not safe to move everything out of branches (#1874) or
    -- loops (#2015); probably we need to put some more intelligence
    -- in here somehow.
    onStm (Let _ _ Match {}) = mempty
    onStm (Let _ _ Loop {}) = mempty
    onStm (Let pat aux e) =
      case isArrayOp (cs <> stmAuxCerts aux) e of
        Just op -> S.singleton (pat, op)
        Nothing -> execState (walkExpM (walker (stmAuxCerts aux)) e) mempty
    onOp more_cs op
      | Just soac <- asSOAC op =
          -- Copies are not safe to move out of nested ops (#1753).
          S.filter (notCopy . snd) $
            execWriter $
              mapSOACM
                identitySOACMapper {mapOnSOACLambda = onLambda more_cs}
                (soac :: SOAC rep)
      | otherwise =
          mempty
    onLambda more_cs lam = do
      tell $ arrayOps (cs <> more_cs) $ lambdaBody lam
      pure lam
    walker more_cs =
      (identityWalker @rep)
        { walkOnBody = const $ modify . (<>) . arrayOps (cs <> more_cs),
          walkOnOp = modify . (<>) . onOp more_cs
        }
    notCopy (ArrayCopy {}) = False
    notCopy _ = True

replaceArrayOps ::
  forall rep.
  (Buildable rep, BuilderOps rep, HasSOAC rep) =>
  M.Map (Pat (LetDec rep)) ArrayOp ->
  Body rep ->
  Body rep
replaceArrayOps substs (Body _ stms res) =
  mkBody (fmap onStm stms) res
  where
    onStm (Let pat aux e) =
      let (cs', e') =
            maybe (mempty, mapExp mapper e) fromArrayOp $ M.lookup pat substs
       in certify cs' $ mkLet' (patIdents pat) aux e'
    mapper =
      (identityMapper @rep)
        { mapOnBody = const $ pure . replaceArrayOps substs,
          mapOnOp = pure . onOp
        }
    onOp op
      | Just (soac :: SOAC rep) <- asSOAC op =
          soacOp . runIdentity $
            mapSOACM identitySOACMapper {mapOnSOACLambda = pure . onLambda} soac
      | otherwise =
          op
    onLambda lam = lam {lambdaBody = replaceArrayOps substs $ lambdaBody lam}

-- Turn
--
--    map (\i -> ... xs[i] ...) (iota n)
--
-- into
--
--    map (\i x -> ... x ...) (iota n) xs
--
-- This is not because we want to encourage the map-iota pattern, but
-- it may be present in generated code.  This is an unfortunately
-- expensive simplification rule, since it requires multiple passes
-- over the entire lambda body.  It only handles the very simplest
-- case - if you find yourself planning to extend it to handle more
-- complex situations (rotate or whatnot), consider turning it into a
-- separate compiler pass instead.
--
-- NOTE: Mybe this should also be handled in the post lambda.
simplifyMapIota ::
  forall rep.
  (Buildable rep, BuilderOps rep, HasSOAC rep) =>
  TopDownRuleOp rep
simplifyMapIota vtable screma_pat aux op
  | Just (Screma w arrs (ScremaForm map_lam scan reduce post_lam) :: SOAC rep) <- asSOAC op,
    Just (p, _) <- find isIota (zip (lambdaParams map_lam) arrs),
    indexings <-
      mapMaybe (indexesWith (paramName p)) . S.toList $
        arrayOps mempty $
          lambdaBody map_lam,
    not $ null indexings = Simplify $ do
      -- For each indexing with iota, add the corresponding array to
      -- the Screma, and construct a new lambda parameter.
      (more_arrs, more_params, replacements) <-
        unzip3 . catMaybes <$> mapM (mapOverArr w) indexings
      let substs = M.fromList replacements
          map_lam' =
            map_lam
              { lambdaParams = lambdaParams map_lam <> more_params,
                lambdaBody = replaceArrayOps substs $ lambdaBody map_lam
              }

      auxing aux . letBind screma_pat . Op . soacOp $
        Screma w (arrs <> more_arrs) (ScremaForm map_lam' scan reduce post_lam)
  where
    isIota (_, arr) = case ST.lookupBasicOp arr vtable of
      Just (Iota _ (Constant o) (Constant s) _, _) ->
        zeroIsh o && oneIsh s
      _ -> False

    -- Find a 'DimFix i', optionally preceded by other DimFixes, and
    -- if so return those DimFixes.
    fixWith i (DimFix j : slice)
      | Var i == j = Just []
      | otherwise = (j :) <$> fixWith i slice
    fixWith _ _ = Nothing

    indexesWith v (pat, idx@(ArrayIndexing cs arr (Slice js)))
      | arr `ST.elem` vtable,
        all (`ST.elem` vtable) $ unCerts cs,
        Just js' <- fixWith v js,
        allNames (`ST.elem` vtable) $ freeIn js' =
          Just (pat, js', idx)
    indexesWith _ _ = Nothing

    properArr [] arr = pure arr
    properArr js arr = do
      arr_t <- lookupType arr
      letExp (baseName arr) $ BasicOp $ Index arr $ fullSlice arr_t $ map DimFix js

    mapOverArr w (pat, js, ArrayIndexing cs arr slice) = do
      arr' <- properArr js arr
      arr_t <- lookupType arr'
      arr'' <-
        if arraySize 0 arr_t == w
          then pure arr'
          else
            certifying cs . letExp (baseName arr <> "_prefix") . BasicOp . Index arr' $
              fullSlice arr_t [DimSlice (intConst Int64 0) w (intConst Int64 1)]
      arr_elem_param <- newParam (baseName arr <> "_elem") (rowType arr_t)
      pure $
        Just
          ( arr'',
            arr_elem_param,
            ( pat,
              ArrayIndexing cs (paramName arr_elem_param) (Slice (drop (length js + 1) (unSlice slice)))
            )
          )
    mapOverArr _ _ = pure Nothing
simplifyMapIota _ _ _ _ = Skip

-- If a Screma's map function contains a transformation
-- (e.g. transpose) on a parameter, create a new parameter
-- corresponding to that transformation performed on the rows of the
-- full array.
moveTransformToInput :: TopDownRuleOp (Wise SOACS)
moveTransformToInput vtable screma_pat aux soac@(Screma w arrs (ScremaForm map_lam scan reduce post_lam))
  | ops <- filter arrayIsMapParam $ S.toList $ arrayOps mempty $ lambdaBody map_lam,
    not $ null ops = Simplify $ do
      (more_arrs, more_params, replacements) <-
        unzip3 . catMaybes <$> mapM mapOverArr ops

      when (null more_arrs) cannotSimplify

      let map_lam' =
            map_lam
              { lambdaParams = lambdaParams map_lam <> more_params,
                lambdaBody = replaceArrayOps (M.fromList replacements) $ lambdaBody map_lam
              }

      auxing aux . letBind screma_pat . Op $
        Screma w (arrs <> more_arrs) (ScremaForm map_lam' scan reduce post_lam)
  where
    -- It is not safe to move the transform if the root array is being
    -- consumed by the Screma.  This is a bit too conservative - it's
    -- actually safe if we completely replace the original input, but
    -- this rule is not that precise.
    consumed = consumedInOp soac
    map_param_names = map paramName (lambdaParams map_lam)
    topLevelPat = (`elem` fmap stmPat (bodyStms (lambdaBody map_lam)))
    onlyUsedOnce arr =
      case filter ((arr `nameIn`) . freeIn) $ stmsToList $ bodyStms $ lambdaBody map_lam of
        _ : _ : _ -> False
        _ -> True

    -- It's not just about whether the array is a parameter;
    -- everything else must be map-invariant.
    arrayIsMapParam (pat', ArrayIndexing cs arr slice) =
      arr `elem` map_param_names
        && allNames (`ST.elem` vtable) (freeIn cs <> freeIn slice)
        && not (null slice)
        && (not (null $ sliceDims slice) || (topLevelPat pat' && onlyUsedOnce arr))
    arrayIsMapParam (_, ArrayRearrange cs arr perm) =
      arr `elem` map_param_names
        && allNames (`ST.elem` vtable) (freeIn cs)
        && not (null perm)
    arrayIsMapParam (_, ArrayReshape cs arr new_shape) =
      arr `elem` map_param_names
        && allNames (`ST.elem` vtable) (freeIn cs <> freeIn new_shape)
    arrayIsMapParam (_, ArrayCopy cs arr) =
      arr `elem` map_param_names
        && allNames (`ST.elem` vtable) (freeIn cs)
    arrayIsMapParam (_, ArrayVar {}) =
      False

    mapOverArr (pat, op)
      | Just (_, arr) <- find ((== arrayOpArr op) . fst) (zip map_param_names arrs),
        arr `notNameIn` consumed = do
          arr_t <- lookupType arr
          let whole_dim = DimSlice (intConst Int64 0) (arraySize 0 arr_t) (intConst Int64 1)
          arr_transformed <- certifying (arrayOpCerts op) $
            letExp (baseName arr <> "_transformed") $
              case op of
                ArrayIndexing _ _ (Slice slice) ->
                  BasicOp $ Index arr $ Slice $ whole_dim : slice
                ArrayRearrange _ _ perm ->
                  BasicOp $ Rearrange arr (0 : map (+ 1) perm)
                ArrayReshape _ _ new_shape ->
                  BasicOp $ Reshape arr $ reshapeInner w new_shape
                ArrayCopy {} ->
                  BasicOp $ Replicate mempty $ Var arr
                ArrayVar {} ->
                  BasicOp $ SubExp $ Var arr
          arr_transformed_t <- lookupType arr_transformed
          arr_transformed_row <- newVName $ baseName arr <> "_transformed_row"
          pure $
            Just
              ( arr_transformed,
                Param mempty arr_transformed_row (rowType arr_transformed_t),
                (pat, ArrayVar mempty arr_transformed_row)
              )
    mapOverArr _ = pure Nothing
moveTransformToInput _ _ _ _ =
  Skip

-- The idea behidn this rule is to tak cases such as
--
--   let ...A... =
--     map (\x -> ...
--              let x = ...
--              ...
--              let y = f(x)
--              ...
--              in ...y ...)
--
-- where 'f' is some transformation like a reshape, and move it out
-- such that we get
--
--   let ...A'... =
--     map (\x -> ...
--              let x = ...
--              ...
--              in ...x ...)
--   let A' = f'(A')
--
-- This can improve simplification in case A' fuses or simplifies with
-- something else.
--
-- TODO: currently we only handle reshapes here, but the principle
-- should actually hold for any ArrayTransform.
moveTransformToOutput :: TopDownRuleOp (Wise SOACS)
moveTransformToOutput vtable screma_pat screma_aux (Screma w arrs (ScremaForm map_lam scan reduce post_lam))
  | (transformed, map_infos, stms') <-
      foldl' onStm ([], zip3 map_res map_rets map_pes, mempty) $ bodyStms $ lambdaBody map_lam,
    (map_res', map_rets', map_pes') <- unzip3 map_infos,
    not $ null transformed,
    -- Should probably account for non-identity lambda.
    isIdentityLambda post_lam =
      Simplify $ do
        (tr_res, tr_rets, tr_names, post) <- unzip4 <$> mapM mkTransformed transformed
        let map_lam' =
              map_lam
                { lambdaBody = mkBody stms' $ nonmap_res <> map_res' <> tr_res,
                  lambdaReturnType = nonmap_rets <> map_rets' <> tr_rets
                }
            pat_names = map patElemName (nonmap_pes <> map_pes') <> tr_names
        post_lam' <- mkIdentityLambda (scan_ts <> map_rets' <> tr_rets)
        auxing screma_aux . letBindNames pat_names . Op $
          Screma w arrs (ScremaForm map_lam' scan reduce post_lam')
        sequence_ post
  where
    scan_ts = concatMap (lambdaReturnType . scanLambda) scan
    num_nonmap_res = scanResults scan + redResults reduce
    (nonmap_pes, map_pes) =
      splitAt num_nonmap_res $ patElems screma_pat
    (nonmap_rets, map_rets) =
      splitAt num_nonmap_res $ lambdaReturnType map_lam
    (nonmap_res, map_res) =
      splitAt num_nonmap_res $ bodyResult $ lambdaBody map_lam

    scope = scopeOf $ bodyStms $ lambdaBody map_lam

    invariantToMap = allNames (`ST.elem` vtable) . freeIn

    onStm (transformed, map_infos, stms) (Let (Pat [pe]) aux (BasicOp (Reshape arr new_shape)))
      | ([(res, _, screma_pe)], map_pesres') <- partition matches map_infos,
        Just t <- typeOf <$> M.lookup arr scope,
        invariantToMap (t, new_shape) =
          let cs = stmAuxCerts aux <> resCerts res
              transform = (arr, cs, BasicOp . flip Reshape (reshapeInner w new_shape))
           in ((t, screma_pe, transform) : transformed, map_pesres', stms)
      where
        matches (r, _, _) = resSubExp r == Var (patElemName pe)
    onStm (transformed, map_infos, stms) stm =
      (transformed, map_infos, stms <> oneStm stm)

    mkTransformed (t, pe, (arr, cs, f)) = do
      v <- newVName (baseName (patElemName pe) <> "_pretr")
      let bind = letBindNames [patElemName pe] $ f v
      pure (SubExpRes cs (Var arr), t, v, bind)
moveTransformToOutput _ _ _ _ =
  Skip

-- | Eliminate statements if it is not an dependency used to form the
-- names given.
eliminate :: (Buildable rep) => Names -> Stms rep -> Stms rep
eliminate deps = snd . eliminateWithDeps deps

-- | As 'eliminate', but also return everything the retained statements and the
-- results depend upon. A lambda parameter is live exactly when it is in this
-- set, which saves traversing the pruned body again just to find its free
-- variables. The pair is lazy in its second component, so a caller that only
-- wants to know what is live need not pay for rebuilding the statements.
eliminateWithDeps :: (Buildable rep) => Names -> Stms rep -> (Names, Stms rep)
eliminateWithDeps deps stms
  -- If nothing needs preserving then nothing is live, as a statement is kept
  -- only when it binds a name already needed, and the set of needed names grows
  -- only from statements we keep.
  | namesNull deps = (mempty, mempty)
  | otherwise = (final_deps, stmsFromList kept)
  where
    -- Walking the statements as a list and rebuilding the sequence once is much
    -- cheaper than peeling them off the right of the sequence, which allocates
    -- a new sequence per statement in both directions.
    (final_deps, kept) = auxiliary deps (reverse (stmsToList stms)) []

    auxiliary deps' [] kept' = (deps', kept')
    auxiliary deps' (stm@(Let v aux e) : stms') kept'
      | any (`nameIn` deps') (patNames v) =
          auxiliary (freeIn (aux, e) <> deps') stms' (stm : kept')
      | otherwise =
          auxiliary deps' stms' kept'

-- | Eliminate statements inside a lambda if they are not used to
-- compute the result.
eliminateByRes :: (Buildable rep) => Lambda rep -> Lambda rep
eliminateByRes lam = lam {lambdaBody = mkBody new_stms res}
  where
    res = bodyResult $ lambdaBody lam
    stms = bodyStms $ lambdaBody lam
    new_stms = eliminate (freeIn res) stms

-- | Prunes unused map results from the pre-lambda in a ScremaForm.
--
-- A ScremaForm contains pre-lambda and post-lambda functions where
-- results from the pre-lambda are passed as arguments to the
-- post-lambda. This function eliminates map-related results from the
-- pre-lambda that don't contribute to the post-lambda's
--
-- results:
--   1. Identifies which post-lambda parameters are never used (dead)
--   2. Removes those parameters from the post-lambda
--   3. Removes the corresponding results from the pre-lambda
--   4. Removes the corresponding return types from the pre-lambda
--
-- Only affects map results; scan and reduction results are preserved.
--
-- Returns: A ScremaForm with unused pre-lambda map results
-- eliminated.
prunePreLambdaMapResults :: (Buildable rep) => ScremaForm rep -> ScremaForm rep
prunePreLambdaMapResults (ScremaForm pre_lam scan red post_lam) =
  ScremaForm new_pre_lam scan red new_post_lam
  where
    (rest_res_p, map_res_p) =
      splitAt (scanResults scan + redResults red) . bodyResult $ lambdaBody pre_lam
    (rest_ts_p, map_ts_p) =
      splitAt (scanResults scan + redResults red) $ lambdaReturnType pre_lam
    (scan_pars_c, map_pars_c) =
      splitAt (scanResults scan) $ lambdaParams temp_post_lam
    new_post_lam = temp_post_lam {lambdaParams = scan_pars_c <> new_map_pars_c}
    new_pre_lam =
      eliminateByRes $
        pre_lam
          { lambdaBody =
              mkBody
                (bodyStms $ lambdaBody pre_lam)
                (rest_res_p <> new_map_res_p),
            lambdaReturnType = rest_ts_p <> new_map_ts_p
          }
    (new_map_res_p, new_map_ts_p, new_map_pars_c) =
      unzip3
        . filter (\(_, _, p) -> paramName p `nameIn` deps)
        $ zip3 map_res_p map_ts_p map_pars_c
    temp_post_lam = eliminateByRes post_lam
    deps = freeIn $ lambdaBody temp_post_lam

-- | Prunes unused scan results from the pre-lambda in a ScremaForm.
--
-- Similar to 'prunePreLambdaMapResults', but for scan
-- operations. Removes entire scan operations when none of their
-- pre-lambda results are used to produce the post-lambda's results.
--
-- For each scan operation (which produces multiple results in the
-- pre-lambda), checks if ANY of the corresponding post-lambda
-- parameters are used. If not, the entire scan and its results are
-- eliminated.
--
-- Returns: A ScremaForm with unused pre-lambda scan results
-- eliminated.
prunePreLambdaScanResults :: (Buildable rep) => ScremaForm rep -> ScremaForm rep
prunePreLambdaScanResults (ScremaForm pre_lam scan red post_lam) =
  ScremaForm new_pre_lam new_scan red new_post_lam
  where
    (scan_res_p, rest_res_p) =
      splitAt (scanResults scan) . bodyResult $ lambdaBody pre_lam
    (scan_ts_p, rest_ts_p) =
      splitAt (scanResults scan) $ lambdaReturnType pre_lam
    (scan_pars_c, map_pars_c) =
      splitAt (scanResults scan) $ lambdaParams temp_post_lam
    new_post_lam = temp_post_lam {lambdaParams = mconcat new_scan_pars_c <> map_pars_c}
    new_pre_lam =
      eliminateByRes $
        pre_lam
          { lambdaBody =
              mkBody
                (bodyStms $ lambdaBody pre_lam)
                (mconcat new_scan_res_p <> rest_res_p),
            lambdaReturnType = mconcat new_scan_ts_p <> rest_ts_p
          }

    chunkByScan :: [a] -> [[a]]
    chunkByScan = chunks (map (length . scanNeutral) scan)

    chunked_scan_res_p = chunkByScan scan_res_p
    chunked_scan_ts_p = chunkByScan scan_ts_p
    chunked_scan_pars_c = chunkByScan scan_pars_c
    (new_scan, new_scan_res_p, new_scan_ts_p, new_scan_pars_c) =
      L.unzip4
        . filter (\(_, _, _, ps) -> any ((`nameIn` deps) . paramName) ps)
        $ L.zip4 scan chunked_scan_res_p chunked_scan_ts_p chunked_scan_pars_c
    temp_post_lam = eliminateByRes post_lam
    deps = freeIn $ lambdaBody temp_post_lam

-- | Prunes all unused results from the pre-lambda in a ScremaForm with scans or
-- reduces (fixed-point).
--
-- Repeatedly prunes unused scan and map results until no further
-- changes occur.  This is necessary because eliminating some results
-- may make other results unused.
--
-- Example: If a map result is only used by a scan operation, and that
-- scan's results don't contribute to the post-lambda's results, then
-- the first pass removes the scan results, and the second pass can
-- then remove the map result.
--
-- Returns: A ScremaForm with all transitively unused pre-lambda
-- results eliminated.
prunePreLambdaResults :: (Buildable rep) => ScremaForm rep -> ScremaForm rep
prunePreLambdaResults form
  -- Performance weak: without scans or reductions, every pre-lambda result is a
  -- map result that the post-lambda consumes directly, so there is nothing here
  -- that the ordinary simplifier will not remove later.
  | null (scremaScans form), null (scremaReduces form) = form
  | otherwise =
      if extent form == extent form' then form' else prunePreLambdaResults form'
  where
    form' = prunePreLambdaScanResults $ prunePreLambdaMapResults form
    -- Both prunings only ever remove results, parameters and statements, so a
    -- round that changes nothing leaves all of these counts alone.  Comparing
    -- them detects a change without comparing the lambda bodies, which may be
    -- very large when this is called on a repeatedly fused SOAC.
    extent (ScremaForm pre scan red post) =
      ( length $ bodyResult $ lambdaBody pre,
        length $ bodyStms $ lambdaBody pre,
        length $ lambdaParams post,
        length $ bodyStms $ lambdaBody post,
        scanResults scan,
        redResults red
      )

-- | Removes duplicate inputs from a ScremaForm's lambda parameters.
--
-- When the same input appears multiple times in the input list (with
-- corresponding duplicate lambda parameters), this function: 1. Keeps
-- only one copy of each distinct input 2. Creates let-bindings in the
-- lambda body to alias the duplicates
--
-- Example: If inputs [x, y, x] map to lambda params [a, b, c], the
-- result will have inputs [x, y] with params [a, b], and a
-- let-binding c = a.
--
-- Arguments:
--  * Input list that corresponds 1:1 with the lambda's parameters
--  * ScremaForm containing the lambda to transform
--
-- Returns:
--  * Deduplicated input list
--  * Modified ScremaForm with updated lambda (fewer params,
--    additional bindings)
dedupInput ::
  (Buildable rep, Ord a) =>
  -- | Inputs
  [a] ->
  -- | Screma
  ScremaForm rep ->
  -- | Deduplicated inputs and new screma
  ([a], ScremaForm rep)
dedupInput inp form = (new_inp, form {scremaLambda = new_lam})
  where
    lam = scremaLambda form
    body = lambdaBody lam
    new_body = mkBody (binds <> bodyStms body) $ bodyResult body
    new_lam = lam {lambdaParams = new_pars, lambdaBody = new_body}
    pars = lambdaParams lam
    auxiliary [] = Nothing
    auxiliary (x : xs) = Just (x, xs)
    pairs = zip inp pars
    (new_inp, new_pars) = unzip $ filter (`elem` keep_pairs) pairs
    keep_pairs = map fst bind_pairs
    bind_pairs =
      mapMaybe auxiliary
        . L.groupBy ((==) `on` fst)
        $ L.sortOn fst pairs
    par_bind_pairs = bimap snd (map snd) <$> bind_pairs
    binds = foldMap mkBinds par_bind_pairs
    mkBinds (par_name, names) =
      stmsFromList $
        map
          ( \name ->
              mkLet [Ident (paramName name) (paramType par_name)]
                . BasicOp
                . SubExp
                . Var
                $ paramName par_name
          )
          names
