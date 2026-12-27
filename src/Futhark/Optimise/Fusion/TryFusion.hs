{-# LANGUAGE TypeFamilies #-}

-- | Facilities for fusing two SOACs.
--
-- When the fusion algorithm decides that it's worth fusing two SOAC
-- statements, this is the module that tries to see if that's
-- possible.  May involve massaging either producer or consumer in
-- various ways.
module Futhark.Optimise.Fusion.TryFusion
  ( FusedSOAC (..),
    Mode (..),
    attemptFusion,
  )
where

import Control.Applicative
import Control.Arrow (first)
import Control.Monad
import Control.Monad.Reader
import Control.Monad.State
import Data.Either (partitionEithers)
import Data.List (find)
import Data.Map.Strict qualified as M
import Data.Maybe
import Futhark.Analysis.HORep.MapNest (MapNest)
import Futhark.Analysis.HORep.MapNest qualified as MapNest
import Futhark.Analysis.HORep.SOAC qualified as SOAC
import Futhark.Construct
import Futhark.IR.SOACS hiding (SOAC (..))
import Futhark.IR.SOACS qualified as Futhark
import Futhark.Optimise.Fusion.Composing
import Futhark.Optimise.Fusion.Screma
import Futhark.Transform.ISRWIM (rwimPossible)
import Futhark.Transform.Rename (renameLambda)
import Futhark.Transform.Substitute

newtype TryFusion a
  = TryFusion
      ( ReaderT
          (Scope SOACS)
          (StateT VNameSource Maybe)
          a
      )
  deriving
    ( Functor,
      Applicative,
      Alternative,
      Monad,
      MonadFail,
      MonadFreshNames,
      HasScope SOACS,
      LocalScope SOACS
    )

tryFusion ::
  (MonadFreshNames m) =>
  TryFusion a ->
  Scope SOACS ->
  m (Maybe a)
tryFusion (TryFusion m) types = modifyNameSource $ \src ->
  case runStateT (runReaderT m types) src of
    Just (x, src') -> (Just x, src')
    Nothing -> (Nothing, src)

liftMaybe :: Maybe a -> TryFusion a
liftMaybe Nothing = fail "Nothing"
liftMaybe (Just x) = pure x

type SOAC = SOAC.SOAC SOACS

inputToOutput :: SOAC.Input -> Maybe (SOAC.ArrayTransform, SOAC.Input)
inputToOutput (SOAC.Input ts ia iat) =
  case SOAC.viewf ts of
    t SOAC.:< ts' -> Just (t, SOAC.Input ts' ia iat)
    SOAC.EmptyF -> Nothing

-- | A fused SOAC contains a bit of extra information.
data FusedSOAC = FusedSOAC
  { -- | The actual SOAC.
    fsSOAC :: SOAC,
    -- | A transformation to be applied to *all* results of the SOAC.
    fsOutputTransform :: SOAC.ArrayTransforms,
    -- | The outputs of the SOAC (i.e. the names in the pattern that
    -- the result of this SOAC should be bound to).
    fsOutNames :: [VName]
  }
  deriving (Show)

inputs :: FusedSOAC -> [SOAC.Input]
inputs = SOAC.inputs . fsSOAC

setInputs :: [SOAC.Input] -> FusedSOAC -> FusedSOAC
setInputs inps ker = ker {fsSOAC = inps `SOAC.setInputs` fsSOAC ker}

tryOptimizeSOAC ::
  Mode ->
  Names ->
  [VName] ->
  SOAC ->
  FusedSOAC ->
  TryFusion FusedSOAC
tryOptimizeSOAC mode unfus_nms outVars soac ker = do
  (soac', ots) <- optimizeSOAC Nothing soac mempty
  -- Output transforms are moved to the consumer for those consumer inputs that
  -- come from the producer (outVars), but it might also be the case that some
  -- producer outputs are returned directly (unfus_nms), in which case the
  -- transforms are not undone. In that case we reject this optimisation.
  guard $ SOAC.nullTransforms ots || unfus_nms == mempty
  let ker' = map (addInitialTransformIfRelevant ots) (inputs ker) `setInputs` ker
      outIdents = zipWith Ident outVars $ SOAC.typeOf soac'
      ker'' = fixInputTypes outIdents ker'
  applyFusionRules mode unfus_nms outVars soac' ker''
  where
    addInitialTransformIfRelevant ots inp
      | SOAC.inputArray inp `elem` outVars =
          SOAC.addInitialTransforms ots inp
      | otherwise =
          inp

tryOptimizeKernel ::
  Mode ->
  Names ->
  [VName] ->
  SOAC ->
  FusedSOAC ->
  TryFusion FusedSOAC
tryOptimizeKernel mode unfus_nms outVars soac ker = do
  ker' <- optimizeKernel (Just outVars) ker
  applyFusionRules mode unfus_nms outVars soac ker'

tryExposeInputs ::
  Mode ->
  Names ->
  [VName] ->
  SOAC ->
  FusedSOAC ->
  TryFusion FusedSOAC
tryExposeInputs mode unfus_nms outVars soac ker = do
  (ker', ots) <- exposeInputs outVars ker
  if SOAC.nullTransforms ots
    then fuseSOACwithKer mode unfus_nms outVars soac ker'
    else do
      guard $ unfus_nms == mempty
      (soac', ots') <- pullOutputTransforms soac ots
      let outIdents = zipWith Ident outVars $ SOAC.typeOf soac'
          ker'' = fixInputTypes outIdents ker'
      if SOAC.nullTransforms ots'
        then applyFusionRules mode unfus_nms outVars soac' ker''
        else fail "tryExposeInputs could not pull SOAC transforms"

fixInputTypes :: [Ident] -> FusedSOAC -> FusedSOAC
fixInputTypes outIdents ker =
  ker {fsSOAC = fixInputTypes' $ fsSOAC ker}
  where
    fixInputTypes' soac =
      map fixInputType (SOAC.inputs soac) `SOAC.setInputs` soac
    fixInputType (SOAC.Input ts v _)
      | Just v' <- find ((== v) . identName) outIdents =
          SOAC.Input ts v $ identType v'
    fixInputType inp = inp

applyFusionRules ::
  Mode ->
  Names ->
  [VName] ->
  SOAC ->
  FusedSOAC ->
  TryFusion FusedSOAC
applyFusionRules mode unfus_nms outVars soac ker =
  tryOptimizeSOAC mode unfus_nms outVars soac ker
    <|> tryOptimizeKernel mode unfus_nms outVars soac ker
    <|> fuseSOACwithKer mode unfus_nms outVars soac ker
    <|> tryExposeInputs mode unfus_nms outVars soac ker

-- | Whether we are doing horizontal or vertical fusion.  Note that
-- vertical also includes "diagonal" fusion, where some producer
-- results are also produced by the final SOAC.
data Mode = Horizontal | Vertical

-- | Attempt fusing the producer into the consumer.
attemptFusion ::
  (HasScope SOACS m, MonadFreshNames m) =>
  Mode ->
  -- | Outputs of the producer that should still be output by the
  -- fusion result (corresponding to "diagonal fusion").
  Names ->
  -- | The outputs of the SOAC.
  [VName] ->
  SOAC ->
  FusedSOAC ->
  m (Maybe FusedSOAC)
attemptFusion mode unfus_nms outVars soac ker = do
  scope <- askScope
  tryFusion (applyFusionRules mode unfus_nms outVars soac ker) scope

-- | Check that the consumer uses all the outputs of the producer unmodified.
mapWriteFusionOK :: [VName] -> FusedSOAC -> Bool
mapWriteFusionOK outVars ker = all (`elem` inpIds) outVars
  where
    inpIds = mapMaybe SOAC.isVarishInput (inputs ker)

-- | The brain of this module: Fusing a SOAC with a Kernel.
fuseSOACwithKer ::
  Mode ->
  Names ->
  [VName] ->
  SOAC ->
  FusedSOAC ->
  TryFusion FusedSOAC
fuseSOACwithKer mode unfus_set outVars soac_p0 ker = do
  -- soac_p0 is not removed from the program until much later, so the copy of it
  -- that ends up inside the fused SOAC must be given fresh names.
  soac_p <- flip SOAC.setLambda soac_p0 <$> renameLambda (SOAC.lambda soac_p0)
  -- We are fusing soac_p into soac_c, i.e, the output of soac_p is going
  -- into soac_c.
  let soac_c = fsSOAC ker
      inp_p_arr = SOAC.inputs soac_p
      inp_c_arr = SOAC.inputs soac_c
      out_p = outVars
      out_c = fsOutNames ker
      lam_p = SOAC.lambda soac_p
      lam_c = SOAC.lambda soac_c
      w = SOAC.width soac_p
      returned_outvars = filter (`nameIn` unfus_set) outVars
      success res_outnms res_soac =
        pure $ ker {fsSOAC = res_soac, fsOutNames = res_outnms}

  -- Can only fuse SOACs with same width.
  guard $ SOAC.width soac_p == SOAC.width soac_c

  -- If we are getting rid of a producer output, then it must be used
  -- exclusively without any transformations.
  let ker_inputs = map SOAC.inputArray (inputs ker)
      okInput v inp = v /= SOAC.inputArray inp || isJust (SOAC.isVarishInput inp)
      inputOrUnfus v = all (okInput v) (inputs ker) || v `notElem` ker_inputs

  guard $ all inputOrUnfus outVars

  outPairs <- forM (zip outVars $ map rowType $ SOAC.typeOf soac_p) $ \(outVar, t) -> do
    outVar' <- newVName $ baseName outVar <> "_elem"
    pure (outVar, Ident outVar' t)

  let mapLikeFusionCheck =
        let (res_lam, new_inp) = fuseMaps unfus_set lam_p inp_p_arr outPairs lam_c inp_c_arr
            (extra_nms, extra_rtps) =
              unzip $
                filter ((`nameIn` unfus_set) . fst) $
                  zip outVars $
                    map (stripArray 1) $
                      SOAC.typeOf soac_p
            res_lam' = res_lam {lambdaReturnType = lambdaReturnType res_lam ++ extra_rtps}
         in (extra_nms, res_lam', new_inp)

  case (soac_c, soac_p, mode) of
    _ | SOAC.width soac_p /= SOAC.width soac_c -> fail "SOAC widths must match."
    (_, _, Horizontal)
      | not (SOAC.nullTransforms $ fsOutputTransform ker) ->
          fail "Horizontal fusion is invalid in the presence of output transforms."
    (_, _, Vertical)
      | unfus_set /= mempty,
        not (SOAC.nullTransforms $ fsOutputTransform ker) ->
          fail
            "Cannot perform diagonal fusion in the presence of output transforms."
    ( SOAC.Screma _ inp_c form_c,
      SOAC.Screma _ inp_p form_p,
      _
      ) ->
        do
          (inp, form, out) <- fuseScrema w inp_p form_p out_p inp_c form_c out_c
          success out $ SOAC.Screma w inp form
          <|> do
            -- If these two scremas cannot be fused, then see what happens if we
            -- turn the producer into a stream. The most common (only?) case of
            -- this mattering is when the producer is a scan and the consumer is
            -- a reduction.
            Just _ <- pure $ Futhark.isMaposcanomapSOAC form_p
            res <- SOAC.soacToStream soac_p
            case res of
              Just (soac_p', newacc_ids) ->
                fuseSOACwithKer
                  mode
                  (namesFromList (map identName newacc_ids) <> unfus_set)
                  (map identName newacc_ids ++ outVars)
                  soac_p'
                  ker
              Nothing -> fail "SOAC could not be turned into stream."

    -- Map-Hist fusion.
    --
    -- The 'inplace' mechanism for kernels already takes care of
    -- checking that the Hist is not writing to any array used in
    -- the Map.
    ( SOAC.Hist _ _ ops _,
      SOAC.Screma _ _ form,
      _
      )
        | isJust $ isMapSOAC form,
          -- 1. all arrays produced by the map are ONLY used (consumed)
          --    by the hist, i.e., not used elsewhere.
          all (`notNameIn` unfus_set) outVars,
          -- 2. all arrays produced by the map are input to the scatter.
          mapWriteFusionOK outVars ker -> do
            let (extra_nms, res_lam', new_inp) = mapLikeFusionCheck
            success (fsOutNames ker ++ extra_nms) $
              SOAC.Hist w new_inp ops res_lam'

    -- Hist-Hist fusion
    ( SOAC.Hist _ _ ops_c _,
      SOAC.Hist _ _ ops_p _,
      Horizontal
      ) -> do
        let p_num_is = sum $ map (shapeRank . histShape) ops_p
            c_num_is = sum $ map (shapeRank . histShape) ops_c
            (body_p, body_c) = (lambdaBody lam_p, lambdaBody lam_c)
            body' =
              Body
                { bodyDec = bodyDec body_p, -- body_p and body_c have the same decorations
                  bodyStms = bodyStms body_p <> bodyStms body_c,
                  bodyResult =
                    take c_num_is (bodyResult body_c)
                      ++ take p_num_is (bodyResult body_p)
                      ++ drop c_num_is (bodyResult body_c)
                      ++ drop p_num_is (bodyResult body_p)
                }
            lam' =
              Lambda
                { lambdaParams = lambdaParams lam_c ++ lambdaParams lam_p,
                  lambdaBody = body',
                  lambdaReturnType =
                    replicate (c_num_is + p_num_is) (Prim int64)
                      ++ drop c_num_is (lambdaReturnType lam_c)
                      ++ drop p_num_is (lambdaReturnType lam_p)
                }
        success (fsOutNames ker ++ returned_outvars) $
          SOAC.Hist w (inp_c_arr <> inp_p_arr) (ops_c <> ops_p) lam'
    (_, SOAC.Hist {}, _) ->
      fail "Cannot fuse a Hist with anything else than a Hist or a Map"
    (SOAC.Hist {}, _, _) ->
      fail "Cannot fuse a Hist with anything else than a Hist or a Map"
    ----------------------------
    -- Stream-Stream Fusions: --
    ----------------------------
    (SOAC.Stream {}, SOAC.Stream {}, _) -> do
      -- fuse two SEQUENTIAL streams
      (res_nms, res_stream) <- fuseStreamHelper (fsOutNames ker) unfus_set outVars outPairs soac_c soac_p
      success res_nms res_stream
    -- If one is a stream, translate the other to a stream as well.--- This ccan
    -- get us in trouble due to possible producing an infinite nesting of Stream
    -- levels, so the overall fusion transform should be careful not to do
    -- stream fusion directly inside streams (or add some other hindrance).
    (SOAC.Stream {}, _, _) -> do
      -- If this rule is matched then soac_p is NOT a stream.
      -- To fuse a stream kernel, we transform soac_p to a stream, which
      -- borrows the sequential/parallel property of the soac_c Stream,
      -- and recursively perform stream-stream fusion.
      res <- SOAC.soacToStream soac_p
      case res of
        Just (soac_p', newacc_ids) ->
          fuseSOACwithKer
            mode
            (namesFromList (map identName newacc_ids) <> unfus_set)
            (map identName newacc_ids ++ outVars)
            soac_p'
            ker
        Nothing -> fail "SOAC could not be turned into stream."
    (_, SOAC.Stream {}, _) -> do
      -- If it reached this case then soac_c is NOT a Stream kernel,
      -- hence transform the kernel's soac to a stream and attempt
      -- stream-stream fusion recursivelly.
      -- The newly created stream corresponding to soac_c borrows the
      -- sequential/parallel property of the soac_p stream.
      res <- SOAC.soacToStream soac_c
      case res of
        Just (soac_c', newacc_ids) ->
          fuseSOACwithKer
            mode
            (namesFromList (map identName newacc_ids) <> unfus_set)
            outVars
            soac_p
            $ ker {fsSOAC = soac_c', fsOutNames = map identName newacc_ids ++ fsOutNames ker}
        Nothing -> fail "SOAC could not be turned into stream."

fuseStreamHelper ::
  [VName] ->
  Names ->
  [VName] ->
  [(VName, Ident)] ->
  SOAC ->
  SOAC ->
  TryFusion ([VName], SOAC)
fuseStreamHelper
  out_kernms
  unfus_set
  outVars
  outPairs
  (SOAC.Stream w2 inp2_arr nes2 lam2)
  (SOAC.Stream _ inp1_arr nes1 lam1) = do
    let unfus_accs = take (length nes1) outVars
    guard $ all (`notElem` map SOAC.inputArray inp2_arr) unfus_accs
    -- very similar to redomap o redomap composition, but need
    -- to remove first the `chunk' parameters of streams'
    -- lambdas and put them in the resulting stream lambda.
    let chunk1 = head $ lambdaParams lam1
        chunk2 = head $ lambdaParams lam2
        hmnms = M.fromList [(paramName chunk2, paramName chunk1)]
        lam20 = substituteNames hmnms lam2
        lam1' = lam1 {lambdaParams = tail $ lambdaParams lam1}
        lam2' = lam20 {lambdaParams = tail $ lambdaParams lam20}
        (res_lam', new_inp) =
          fuseRedomap
            unfus_set
            outVars
            lam1'
            []
            nes1
            inp1_arr
            outPairs
            lam2'
            []
            nes2
            inp2_arr
        res_lam'' = res_lam' {lambdaParams = chunk1 : lambdaParams res_lam'}
        unfus_arrs = filter (`notElem` unfus_accs) $ filter (`nameIn` unfus_set) outVars
    pure
      ( unfus_accs ++ out_kernms ++ unfus_arrs,
        SOAC.Stream w2 new_inp (nes1 ++ nes2) res_lam''
      )
fuseStreamHelper _ _ _ _ _ _ = fail "Cannot Fuse Streams!"

-- Here follows optimizations and transforms to expose fusability.

optimizeKernel :: Maybe [VName] -> FusedSOAC -> TryFusion FusedSOAC
optimizeKernel inp ker = do
  (soac, resTrans) <- optimizeSOAC inp (fsSOAC ker) (fsOutputTransform ker)
  pure $ ker {fsSOAC = soac, fsOutputTransform = resTrans}

optimizeSOAC ::
  Maybe [VName] ->
  SOAC ->
  SOAC.ArrayTransforms ->
  TryFusion (SOAC, SOAC.ArrayTransforms)
optimizeSOAC inp soac os = do
  res <- foldM comb (False, soac, os) optimizations
  case res of
    (False, _, _) -> fail "No optimisation applied"
    (True, soac', os') -> pure (soac', os')
  where
    comb (changed, soac', os') f =
      do
        (soac'', os'') <- f inp soac' os
        pure (True, soac'', os'')
        <|> pure (changed, soac', os')

type Optimization =
  Maybe [VName] ->
  SOAC ->
  SOAC.ArrayTransforms ->
  TryFusion (SOAC, SOAC.ArrayTransforms)

optimizations :: [Optimization]
optimizations = [iswim, unflattenAccOnlyMap]

iswim ::
  Maybe [VName] ->
  SOAC ->
  SOAC.ArrayTransforms ->
  TryFusion (SOAC, SOAC.ArrayTransforms)
iswim _ (SOAC.Screma w arrs form) ots
  | Just [Futhark.Scan scan_fun nes] <- Futhark.isScanSOAC form,
    Just (map_pat, map_aux, map_w, map_fun) <- rwimPossible scan_fun,
    Just nes_names <- mapM subExpVar nes = do
      let nes_idents = zipWith Ident nes_names $ lambdaReturnType scan_fun
          map_nes = map SOAC.identInput nes_idents
          map_arrs' = map_nes ++ map (SOAC.transposeInput 0 1) arrs
          (scan_acc_params, scan_elem_params) =
            splitAt (length arrs) $ lambdaParams scan_fun
          map_params =
            map removeParamOuterDim scan_acc_params
              ++ map (setParamOuterDimTo w) scan_elem_params
          map_rettype = map (`setOuterSize` w) $ lambdaReturnType scan_fun

          scan_params = lambdaParams map_fun
          scan_body = lambdaBody map_fun
          scan_rettype = lambdaReturnType map_fun
          scan_fun' = Lambda scan_params scan_rettype scan_body
          nes' = map Var $ take (length map_nes) $ map paramName map_params
          arrs' = drop (length map_nes) $ map paramName map_params

      scan_form <- scanSOAC [Futhark.Scan scan_fun' nes']

      let map_body =
            mkBody
              ( oneStm $
                  Let (setPatOuterDimTo w map_pat) (defAux ()) . Op $
                    Futhark.Screma w arrs' scan_form
              )
              $ varsRes
              $ patNames map_pat
          map_fun' = Lambda map_params map_rettype map_body
          perm = case lambdaReturnType scan_fun of -- instead of map_fun
            [] -> []
            t : _ -> 1 : 0 : [2 .. arrayRank t]

      (,ots SOAC.|> SOAC.Rearrange map_aux perm)
        . SOAC.Screma map_w map_arrs'
        <$> mapSOAC map_fun'
iswim _ _ _ =
  fail "ISWIM does not apply."

-- | When a pure-map Screma returns exclusively accumulator results and some
-- non-accumulator inputs carry a 2D-to-1D flattening Reshape transform, we
-- can "unflatten" the map:
--
--   Screma(n*m, {flat_a1:[n*m]t1, ..., acc_p:acc(...)}, lam)
--   where lam : (t1, ..., acc) → acc
--
-- becomes
--
--   Screma(n, {a1:[n][m]t1, ..., acc_p:acc(...)}, outer_lam)
--   where outer_lam = \(row_a1:[m]t1, ..., acc_p:acc(...)) →
--     Screma(m, {row_a1, ..., acc_p}, lam)
--
-- This exposes the 2D inputs directly, enabling the standard fusion rules to
-- fuse the resulting Screma(n,...) with an upstream Screma(n,...) producer.
unflattenAccOnlyMap ::
  Maybe [VName] ->
  SOAC ->
  SOAC.ArrayTransforms ->
  TryFusion (SOAC, SOAC.ArrayTransforms)
unflattenAccOnlyMap (Just outVars) (SOAC.Screma _nm inps form) ots = do
  lam <- liftMaybe $ isMapSOAC form
  -- All results must be accumulator types.
  guard $ all isAcc $ lambdaReturnType lam
  -- Only apply when the producer outputs non-scalar rows (rank > 1), meaning
  -- pullReshape cannot handle this case (it requires scalar-leaf map nests).
  -- When the producer outputs scalars, the simpler prepend approach works fine.
  outVarTypes <- mapM lookupType outVars
  guard $ any ((> 1) . arrayRank) outVarTypes
  -- Partition inputs paired with their lambda params: those with a 2D→1D
  -- flattening Reshape vs. those that pass through unchanged (acc params).
  -- A flattening reshape: base type is 2D, first transform collapses it to 1D.
  let classifyInp (inp@(SOAC.Input ts _v base_t), p)
        | SOAC.Reshape _aux ns SOAC.:< ts' <- SOAC.viewf ts,
          arrayRank base_t == 2,
          shapeRank (newShape ns) == 1 =
            Left (SOAC.Input ts' _v base_t, p)
        | otherwise =
            Right (inp, p)
      (flat_pairs, pass_pairs) =
        partitionEithers $ zipWith (curry classifyInp) inps (lambdaParams lam)
  -- Need at least one flattened input.
  guard $ not (null flat_pairs)
  -- The non-flattened inputs must be accumulators, because we are changing the
  -- width of the SOAC.
  guard $ all (isAcc . SOAC.inputType . fst) pass_pairs
  -- All flattened inputs must agree on the outer dim n and inner dim m.
  let dims2d base_t = (arraySize 0 base_t, arraySize 1 base_t)
      getBaseTy (SOAC.Input _ _ base_t, _) = base_t
      (n, m) = dims2d (getBaseTy (head flat_pairs))
  guard $ all ((== (n, m)) . dims2d . getBaseTy) flat_pairs
  -- The lambda params for the flat inputs get their type changed from [n*m]t
  -- to [m]t (a single row).  Pass-through params are unchanged.
  let mkRowParam (_, p) = p {paramDec = rowType (paramDec p)}
      flat_row_params = map mkRowParam flat_pairs
      pass_params = map snd pass_pairs
      inner_lam_params = flat_row_params ++ pass_params
  inner_lam <- renameLambda $ lam {lambdaParams = inner_lam_params}
  inner_form <- mapSOAC inner_lam
  -- Inner Screma over m: plain-variable inputs for the row params, then
  -- plain-variable inputs for the pass-through (acc) params.
  let inner_inps =
        map (SOAC.identInput . paramToIdent) flat_row_params
          ++ map (SOAC.identInput . paramToIdent) pass_params
      inner_soac = SOAC.Screma m inner_inps inner_form
  -- Outer lambda: same param names but outer params have type [m]t (rows).
  let outer_lam_params = flat_row_params ++ pass_params
  outer_lam <- runLambdaBuilder outer_lam_params $ do
    inner_exp <- SOAC.toExp inner_soac
    res <- letTupExp "inner_acc" inner_exp
    pure $ map (subExpRes . Var) res
  outer_form <- mapSOAC outer_lam
  -- Outer Screma over n: 2D inputs (flatten reshape stripped) then pass-through.
  let outer_inps = map fst flat_pairs ++ map fst pass_pairs
  pure (SOAC.Screma n outer_inps outer_form, ots)
unflattenAccOnlyMap _ _ _ =
  fail "unflattenAccOnlyMap does not apply."

paramToIdent :: Param Type -> Ident
paramToIdent p = Ident (paramName p) (paramType p)

removeParamOuterDim :: LParam SOACS -> LParam SOACS
removeParamOuterDim param =
  let t = rowType $ paramType param
   in param {paramDec = t}

setParamOuterDimTo :: SubExp -> LParam SOACS -> LParam SOACS
setParamOuterDimTo w param =
  let t = paramType param `setOuterSize` w
   in param {paramDec = t}

setPatOuterDimTo :: SubExp -> Pat Type -> Pat Type
setPatOuterDimTo w = fmap (`setOuterSize` w)

-- Now for fiddling with transpositions...

commonTransforms ::
  [VName] ->
  [SOAC.Input] ->
  (SOAC.ArrayTransforms, [SOAC.Input])
commonTransforms interesting inps = commonTransforms' inps'
  where
    inps' =
      [ (SOAC.inputArray inp `elem` interesting, inp)
      | inp <- inps
      ]

commonTransforms' :: [(Bool, SOAC.Input)] -> (SOAC.ArrayTransforms, [SOAC.Input])
commonTransforms' inps =
  case foldM inspect (Nothing, []) inps of
    Just (Just mot, inps') -> first (mot SOAC.<|) $ commonTransforms' $ reverse inps'
    _ -> (SOAC.noTransforms, map snd inps)
  where
    -- Two reshapes with the same shape are compatible even if their certs differ;
    -- merge the certs to produce a single common reshape transform.
    compatibleTransforms (SOAC.Reshape aux1 shape1) (SOAC.Reshape aux2 shape2)
      | shape1 == shape2 =
          Just $ SOAC.Reshape (aux1 <> aux2) shape1
    compatibleTransforms ot1 ot2
      | ot1 == ot2 = Just ot1
    compatibleTransforms _ _ = Nothing

    inspect (mot, prev) (True, inp) =
      case (mot, inputToOutput inp) of
        (Nothing, Just (ot, inp')) -> Just (Just ot, (True, inp') : prev)
        (Just ot1, Just (ot2, inp'))
          | Just combined <- compatibleTransforms ot1 ot2 ->
              Just (Just combined, (True, inp') : prev)
        _ -> Nothing
    inspect (mot, prev) inp = Just (mot, inp : prev)

mapDepth :: MapNest -> Int
mapDepth (MapNest.MapNest _ lam levels _) =
  min resDims (length levels) + 1
  where
    resDims = minDim $ case levels of
      [] -> lambdaReturnType lam
      nest : _ -> MapNest.nestingReturnType nest
    minDim [] = 0
    minDim (t : ts) = foldl min (arrayRank t) $ map arrayRank ts

pullRearrange ::
  SOAC ->
  SOAC.ArrayTransforms ->
  TryFusion (SOAC, SOAC.ArrayTransforms)
pullRearrange soac ots = do
  nest <- liftMaybe =<< MapNest.fromSOAC soac
  SOAC.Rearrange cs perm SOAC.:< ots' <- pure $ SOAC.viewf ots
  if rearrangeReach perm <= mapDepth nest
    then do
      let -- Expand perm to cover the full extent of the input dimensionality
          perm' inp = take r perm ++ [length perm .. r - 1]
            where
              r = SOAC.inputRank inp
          addPerm inp = SOAC.addTransform (SOAC.Rearrange cs $ perm' inp) inp
          inputs' = map addPerm $ MapNest.inputs nest
      soac' <-
        MapNest.toSOAC $
          inputs' `MapNest.setInputs` rearrangeReturnTypes nest perm
      pure (soac', ots')
    else fail "Cannot pull transpose"

pullIndex ::
  SOAC ->
  SOAC.ArrayTransforms ->
  TryFusion (SOAC, SOAC.ArrayTransforms)
pullIndex (SOAC.Screma _ inps form) ots
  | SOAC.Index cs slice@(Slice (ds@(DimSlice _ w' _) : inner_ds))
      SOAC.:< ots' <-
      SOAC.viewf ots,
    Just lam <- isMapSOAC form = do
      let sliceInput inp =
            SOAC.addTransform
              (SOAC.Index cs (fullSlice (SOAC.inputType inp) [ds]))
              inp
          sliceRes (SubExpRes rcs (Var v)) =
            certifying rcs
              . fmap subExpRes
              . letSubExp (baseName v <> "_sliced")
              $ BasicOp (Index v (Slice inner_ds))
          sliceRes r = pure r
          inner_changed =
            any
              ((/= stripDims 1 (sliceShape slice)) . arrayShape)
              (lambdaReturnType lam)
      lam' <-
        if not inner_changed
          then pure lam
          else
            runLambdaBuilder (lambdaParams lam) $
              mapM sliceRes =<< bodyBind (lambdaBody lam)
      (,ots') . SOAC.Screma w' (map sliceInput inps) <$> mapSOAC lam'
pullIndex _ _ = fail "Cannot pull index"

pushRearrange ::
  [VName] ->
  SOAC ->
  SOAC.ArrayTransforms ->
  TryFusion (SOAC, SOAC.ArrayTransforms)
pushRearrange inpIds soac ots = do
  nest <- liftMaybe =<< MapNest.fromSOAC soac
  (perm, inputs') <- liftMaybe $ fixupInputs inpIds $ MapNest.inputs nest
  if rearrangeReach perm <= mapDepth nest
    then do
      let invertRearrange = SOAC.Rearrange mempty $ rearrangeInverse perm
      soac' <-
        MapNest.toSOAC $
          inputs'
            `MapNest.setInputs` rearrangeReturnTypes nest perm
      pure (soac', invertRearrange SOAC.<| ots)
    else fail "Cannot push transpose"

-- | Actually also rearranges indices.
rearrangeReturnTypes :: MapNest -> [Int] -> MapNest
rearrangeReturnTypes nest@(MapNest.MapNest w body nestings inps) perm =
  MapNest.MapNest
    w
    body
    ( zipWith
        setReturnType
        nestings
        $ drop 1
        $ iterate (map rowType) ts
    )
    inps
  where
    origts = MapNest.typeOf nest
    -- The permutation may be deeper than the rank of the type,
    -- but it is required that it is an identity permutation
    -- beyond that.  This is supposed to be checked as an
    -- invariant by whoever calls rearrangeReturnTypes.
    rearrangeType' t = rearrangeType (take (arrayRank t) perm) t
    ts = map rearrangeType' origts

    setReturnType nesting t' =
      nesting {MapNest.nestingReturnType = t'}

fixupInputs :: [VName] -> [SOAC.Input] -> Maybe ([Int], [SOAC.Input])
fixupInputs inpIds inps =
  case mapMaybe inputRearrange $ filter exposable inps of
    perm : _ -> do
      inps' <- mapM (fixupInput (rearrangeReach perm) perm) inps
      pure (perm, inps')
    _ -> Nothing
  where
    exposable = (`elem` inpIds) . SOAC.inputArray

    inputRearrange (SOAC.Input ts _ _)
      | _ SOAC.:> SOAC.Rearrange _ perm <- SOAC.viewl ts = Just perm
    inputRearrange _ = Nothing

    fixupInput d perm inp
      | r <- SOAC.inputRank inp,
        r >= d =
          Just $ SOAC.addTransform (SOAC.Rearrange mempty $ take r perm) inp
      | otherwise = Nothing

pullReshape :: SOAC -> SOAC.ArrayTransforms -> TryFusion (SOAC, SOAC.ArrayTransforms)
pullReshape soac ots = do
  Just mapnest <- MapNest.fromSOAC soac
  SOAC.Reshape cs newshape SOAC.:< ots' <- pure $ SOAC.viewf ots
  -- This handles only the easy case where the underlying lambda is
  -- scalar. The more complicated cases could also be handled, but
  -- requires more tricky checks.
  guard $
    all
      ((== MapNest.depth mapnest) . arrayRank)
      (MapNest.typeOf mapnest)
  -- Reshaping the nest changes its parallel dimensions, e.g. an unflattening
  -- splits one dimension into several. When the innermost lambda contains a
  -- SOAC (such as a reduction), this can inhibit later optimisations: a matrix
  -- multiplication whose result is unflattened becomes a nest where one operand
  -- varies with two of the dimensions, which tiling cannot handle (see
  -- tests/tiling/tiling_mm_unflatten.fut). In that case we only allow
  -- coercions. As a simple heuristic, we only look at the top-level statements
  -- of the innermost lambda. The proper solution is for tiling to handle such
  -- nests.
  guard $
    reshapeKind newshape == ReshapeCoerce
      || not (any (isSOAC . stmExp) (bodyStms (lambdaBody (MapNest.mapNestLambda mapnest))))
  mapnest' <- MapNest.reshape cs newshape mapnest
  soac' <- MapNest.toSOAC mapnest'
  pure (soac', ots')
  where
    isSOAC Op {} = True
    isSOAC _ = False

-- Tie it all together in exposeInputs (for making inputs to a
-- consumer available) and pullOutputTransforms (for moving
-- output-transforms of a producer to its inputs instead).

exposeInputs ::
  [VName] ->
  FusedSOAC ->
  TryFusion (FusedSOAC, SOAC.ArrayTransforms)
exposeInputs inpIds ker =
  (exposeInputs' =<< pushRearrange')
    <|> (exposeInputs' =<< pullRearrange')
    <|> (exposeInputs' =<< pullReshape')
    <|> (exposeInputs' =<< pullIndex')
    <|> exposeInputs' ker
  where
    ot = fsOutputTransform ker

    pushRearrange' = do
      (soac', ot') <- pushRearrange inpIds (fsSOAC ker) ot
      pure
        ker
          { fsSOAC = soac',
            fsOutputTransform = ot'
          }

    pullRearrange' = do
      (soac', ot') <- pullRearrange (fsSOAC ker) ot
      unless (SOAC.nullTransforms ot') $
        fail "pullRearrange was not enough"
      pure
        ker
          { fsSOAC = soac',
            fsOutputTransform = SOAC.noTransforms
          }

    pullReshape' = do
      (soac', ot') <- pullReshape (fsSOAC ker) ot
      unless (SOAC.nullTransforms ot') $
        fail "pullReshape was not enough"
      pure
        ker
          { fsSOAC = soac',
            fsOutputTransform = SOAC.noTransforms
          }

    pullIndex' = do
      (soac', ot') <- pullIndex (fsSOAC ker) ot
      unless (SOAC.nullTransforms ot') $
        fail "pullIndex was not enough"
      pure
        ker
          { fsSOAC = soac',
            fsOutputTransform = SOAC.noTransforms
          }

    exposeInputs' ker' =
      case commonTransforms inpIds $ inputs ker' of
        (ot', inps')
          | all exposed inps' ->
              pure (ker' {fsSOAC = inps' `SOAC.setInputs` fsSOAC ker'}, ot')
        _ -> fail "Cannot expose"

    exposed (SOAC.Input ts _ _)
      | SOAC.nullTransforms ts = True
    exposed inp = SOAC.inputArray inp `notElem` inpIds

outputTransformPullers ::
  [ SOAC ->
    SOAC.ArrayTransforms ->
    TryFusion (SOAC, SOAC.ArrayTransforms)
  ]
outputTransformPullers = [pullRearrange, pullReshape, pullIndex]

pullOutputTransforms ::
  SOAC ->
  SOAC.ArrayTransforms ->
  TryFusion (SOAC, SOAC.ArrayTransforms)
pullOutputTransforms = attempt outputTransformPullers
  where
    attempt [] _ _ = fail "Cannot pull anything"
    attempt (p : ps) soac ots =
      do
        (soac', ots') <- p soac ots
        if SOAC.nullTransforms ots'
          then pure (soac', SOAC.noTransforms)
          else pullOutputTransforms soac' ots' <|> pure (soac', ots')
        <|> attempt ps soac ots
