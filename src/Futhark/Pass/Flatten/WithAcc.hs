-- | Flattening of 'WithAcc'.
--
-- The basic idea is that in the nonuniform case, we change the 'WithAcc' to be
-- over the rows of the data array of the irregular representation, where a row
-- is an element of the accumulator. We then update all the 'UpdateAcc'
-- operations to compute flat row indexes, via the usual metadata arrays. The
-- rows must have the same shape in every segment.
--
-- One accumulator may cover several arrays with different row shapes. The
-- offsets of each array count its own elements, so we divide them by its row
-- size to obtain row offsets. These agree for all arrays whose rows are
-- nonempty, and are zero for those whose rows are empty, so the row offset of
-- the accumulator is their maximum. The number of rows is computed the same
-- way.
module Futhark.Pass.Flatten.WithAcc
  ( flattenWithAcc,
  )
where

import Control.Monad
import Data.Foldable
import Data.List qualified as L
import Data.Map qualified as M
import Futhark.IR.GPU
import Futhark.IR.SOACS
import Futhark.MonadFreshNames
import Futhark.Pass.Flatten.Distribute
import Futhark.Pass.Flatten.General
import Futhark.Tools
import Futhark.Transform.ToGPU (soacsLambdaToGPU)
import Futhark.Util.IntegralExp (quot)
import Prelude hiding (div, quot, rem)

-- | Convert element counts of arrays with the given row sizes to a row count.
toRows :: [(TPrimExp Int64 VName, TPrimExp Int64 VName)] -> TPrimExp Int64 VName
toRows = foldl1 sMax64 . map (\(x, row_size) -> x `quot` sMax64 1 row_size)

indexIrreg ::
  (MonadBuilder m, BranchType (Rep m) ~ ExtType) =>
  [(IrregularRep, SubExp)] ->
  SubExp ->
  Safety ->
  ShapeBase SubExp ->
  [SubExp] ->
  m SubExp
indexIrreg reps is safety shape js = do
  offsets <- forM reps $ \(rep, _) ->
    letSubExp "uacc_segment_offset" =<< eIndex (irregularO rep) [eSubExp is]
  flat <-
    letSubExp "flat_uacc_idx" <=< toExp $
      toRows (zip (map pe64 offsets) (map (pe64 . snd) reps))
        + flattenIndex
          (map pe64 (shapeDims shape))
          (map pe64 js)
  case safety of
    Unsafe -> pure flat
    -- The original per-segment index 'js' may be out of bounds, which for a
    -- safe 'UpdateAcc' is a deliberate no-op. Adding the segment offset might
    -- turn such an out-of-bounds index into an in-bounds index into a
    -- neighbouring segment, so we must preserve the out-of-boundedness
    -- explicitly.
    Safe -> do
      inbounds <- letSubExp "uacc_inbounds" =<< eShapeInBounds shape (map eSubExp js)
      letSubExp "uacc_flat_idx"
        =<< eIf
          (eSubExp inbounds)
          (eBody [eSubExp flat])
          (eBody [eSubExp (intConst Int64 (-1))])

-- If just one input is nonuniform, we treat them all as nonuniform.
flattenWithAcc ::
  FlattenOps ->
  Segments ->
  DistEnv ->
  DistInputs ->
  [DistResult] ->
  Pat Type ->
  StmAux () ->
  [WithAccInput SOACS] ->
  Lambda SOACS ->
  FlattenM DistEnv
flattenWithAcc ops segments env inps distres withacc_pat withacc_aux withacc_inputs acc_lam = do
  lam_params' <- newAccLamParams $ lambdaParams acc_lam

  iota_w <- genShapeIota (flattenSegLevel ops) $ segmentsShape segments

  iota_p <- newParam "iota_p" $ Prim int64
  -- Type in DistInputFree is parameter type
  let iota_w_t = Prim int64
  let iota_se = Var (paramName iota_p)

  -- Potentially change to distres option.
  let nonuniform =
        not $
          all (\(_, arrs, _) -> all (isRegularInputArr env inps) arrs) withacc_inputs

  (withacc_inputs', trAccIndex, non_uniform_reps) <-
    if nonuniform
      then do
        (withacc_inputs', input_reps) <-
          mapAndUnzipM onNonuniformInput withacc_inputs
        let trAccIndex c safety is = do
              ((shape, _, _), reps) <-
                L.lookup c $
                  zip (map paramName lam_params') $
                    zip withacc_inputs input_reps
              Just $ L.singleton <$> indexIrreg reps iota_se safety shape is
        pure (withacc_inputs', trAccIndex, concatMap (map fst) input_reps)
      else do
        withacc_inputs' <- mapM onUniformInput withacc_inputs
        let trAccIndex c _safety is = do
              _ <- L.lookup c $ zip (map paramName lam_params') withacc_inputs
              Just $ do
                iota_se_unflat <-
                  mapM (letSubExp "iota_idx" <=< toExp) $
                    unflattenIndex (segmentDims segments) (pe64 iota_se)
                pure $ iota_se_unflat ++ is
        pure (withacc_inputs', trAccIndex, [])
  let trAccShape c = do
        (ispace, _, _) <- L.lookup c $ zip (map paramName lam_params') withacc_inputs'
        pure ispace
      sf = (trAccShape, trAccIndex)

  acc_lam_body <-
    runBodyBuilder $
      localScope (scopeOfLParams lam_params') $
        bodyBind . lambdaBody =<< trLam sf acc_lam

  scope <- askScope
  let orig_acc_params = drop num_accs $ lambdaParams acc_lam
      lam_params_tr = map (trParam sf) lam_params'
      acc_params_tr = drop num_accs lam_params_tr
      interchanged_inps =
        (paramName iota_p, DistInputFree iota_w iota_w_t)
          : [ (paramName p, DistInputFree (paramName acc) (paramType acc))
            | -- This could potentially be wrong but since it's acc type it should be fine.
              (p, acc) <- zip orig_acc_params acc_params_tr
            ]
          ++ inps

  let (withacc_new_inputs, withacc_dstms) =
        distributeBodyWith ops scope segments interchanged_inps acc_lam_body

  let num_acc_results = sum [length arrs | (_, arrs, _) <- withacc_inputs]
      (distres_withacc, distres_normal) = splitAt num_acc_results distres

  structures <-
    zipWithM resultStructure distres_normal $
      drop num_acc_results (patTypes withacc_pat)

  withacc_lam' <- mkLambda (map (trParam sf) lam_params') $ do
    env' <- foldM (flattenDistStm ops segments) env withacc_dstms
    reps <-
      mapM
        (liftWithAccResult (flattenSegLevel ops) segments withacc_new_inputs env')
        (zip distres (bodyResult $ lambdaBody acc_lam))
    subExpsRes
      <$> zipWithM repToResult (replicate num_acc_results Nothing <> structures) reps

  withacc_out_vs <-
    certifying (distCerts inps withacc_aux env) $
      letTupExp "withacc_flatten_out" (WithAcc withacc_inputs' withacc_lam')

  -- The accumulator results are handled differently in the nonuniform case,
  -- since we do not have metadata for them and since all of them are turned
  -- flat even when they might actually be regular. We can still turn the
  -- distres that are regular into Regulars here.
  let (withacc_out_vs_wo, withacc_out_vs_no) = splitAt num_acc_results withacc_out_vs
      out_reps_normal = zipWith outRep structures withacc_out_vs_no
  out_reps_withacc <-
    if nonuniform
      then mapM mkNonuniformWithAccRep (zip3 withacc_out_vs_wo non_uniform_reps distres_withacc)
      else pure $ map Regular withacc_out_vs_wo
  insertRepsM (zip (map distResTag $ distres_withacc ++ distres_normal) (out_reps_withacc ++ out_reps_normal)) env
  where
    newAccLamParams ps = do
      let (cert_ps, acc_ps) = splitAt num_accs ps
      -- Should not rename the certificates.
      acc_ps' <- forM acc_ps $ \(Param attrs v t) ->
        Param attrs <$> newName v <*> pure t
      pure $ cert_ps <> acc_ps'

    num_accs = length withacc_inputs

    onOpWithIndexRank index_rank (op_lam, nes) = do
      -- We need to add an additional index parameter because we are extending
      -- the index space of the accumulator. In the uniform case we have the
      -- full index space of the segments, while in the nonuniform case we only
      -- have one additional dimension.
      idx_ps <- replicateM index_rank $ newParam "idx" $ Prim int64
      pure
        ( soacsLambdaToGPU $
            op_lam {lambdaParams = idx_ps <> lambdaParams op_lam},
          nes
        )

    -- Let's use liftSubExpRegular here
    onUniformInput (shape, arrs, op) =
      (segmentsShape segments <> shape,,)
        <$> mapM onArr arrs
        <*> traverse (onOpWithIndexRank (segmentsRank segments)) op
      where
        onArr arr = do
          arr_t <- lookupInputType inps arr
          let arr_shape = arrayShape arr_t
              expected_shape = segmentsShape segments <> arr_shape
          liftSubExpRegular (flattenSegLevel ops) segments inps env expected_shape (Var arr)

    onNonuniformOp rank (op, nes) = do
      let (old_idx_ps, value_ps) = splitAt rank $ lambdaParams op
          old_indices_used =
            any (\p -> paramName p `nameIn` freeIn (lambdaBody op)) old_idx_ps
      -- XXX: It is possible to change the lambda body to restore the indices based on flat_idx_p and handle this.
      when old_indices_used $
        error "flattenWithAcc: accumulator operator uses nonuniform indices"
      flat_idx_p <- newParam "flat_idx" $ Prim int64
      pure
        ( soacsLambdaToGPU $
            op
              { lambdaParams = flat_idx_p : value_ps
              },
          nes
        )
    onNonuniformInput (shape, arrs, op) = do
      reps <- mapM (getIrregRep (flattenSegLevel ops) segments env inps) arrs
      -- We need to ensure that the irregular arrays are dense
      reps_dense <- mapM (ensureDenseIrregular (flattenSegLevel ops) "withacc_input") reps
      let arrs' = map irregularD reps_dense
      elem_shapes <-
        mapM (fmap (stripDims (shapeRank shape) . arrayShape) . lookupInputType inps) arrs
      when (any (any (isVariant inps) . shapeDims) elem_shapes) $
        error "flattenWithAcc: accumulator elements vary in size between segments"
      row_sizes <-
        forM elem_shapes $
          letSubExp "withacc_row_size" <=< toExp . product . map pe64 . shapeDims
      ws <- mapM (fmap (arraySize 0) . lookupType) arrs'
      num_rows <-
        letSubExp "withacc_num_rows" <=< toExp $
          toRows (zip (map pe64 ws) (map pe64 row_sizes))
      arrs'' <- forM (zip arrs' elem_shapes) $ \(v, elem_shape) -> do
        v_t <- lookupType v
        letExp (baseName v <> "_withacc_input_reshaped") . BasicOp $
          Reshape v $
            reshapeAll (arrayShape v_t) (Shape [num_rows] <> elem_shape)
      (,zip reps_dense row_sizes) . (Shape [num_rows],arrs'',)
        <$> traverse (onNonuniformOp (shapeRank shape)) op

    -- An irregular result crosses the WithAcc boundary as its data array
    -- alone, with the structure from 'resultStructure', so it must be dense.
    ensureDenseRep lvl (Irregular irreg) =
      Irregular <$> ensureDenseIrregular lvl "withacc_result" irreg
    ensureDenseRep _ rep = pure rep

    liftWithAccResult lvl segs inputs env' (dist_res, res) =
      case resSubExp res of
        Var v -> do
          let (Just (t, rep)) = M.lookup v $ inputReps inputs env'
          if isAcc t
            then
              pure rep
            else
              ensureDenseRep lvl =<< liftDistResultRep lvl segs inputs env' dist_res res
        Constant _ -> ensureDenseRep lvl =<< liftDistResultRep lvl segs inputs env' dist_res res

    -- The sizes of the segments of an irregular result are computed inside
    -- the WithAcc, so they are not in scope outside it. Its type may only refer
    -- to names bound outside, however, so we compute the structure of the
    -- result from its type before the WithAcc.
    resultStructure dist_res t
      | isRegularDistResult dist_res = pure Nothing
      | otherwise = do
          let lvl = flattenSegLevel ops
              segments_shape = segmentsShape segments
          sizes <-
            letExp "withacc_res_sizes" <=< segMap lvl (shapeDims segments_shape) $ \is -> do
              dims <- readTypeDims segments env is inps t
              fmap (subExpsRes . pure) . letSubExp "withacc_res_size" <=< toExp $
                product (map pe64 dims)
          num_segments <- letSubExp "num_segments" <=< toExp $ segmentCount segments
          segs <-
            letExp "withacc_res_segs" . BasicOp $
              Reshape sizes (reshapeAll segments_shape (Shape [num_segments]))
          (_, offsets, num_data) <- exScanAndSum lvl segs
          flags <- genFlags lvl num_data offsets
          pure $ Just (IrregularRep segs flags offsets, num_data)

    repToResult Nothing (Regular v) = pure $ Var v
    repToResult (Just (_, num_data)) (Irregular irreg) = do
      let elems = irregularD irreg
      elems_t <- lookupType elems
      fmap Var . letExp "withacc_res_elems" . BasicOp $
        Reshape elems (reshapeAll (arrayShape elems_t) (Shape [num_data]))
    repToResult _ _ = error "flattenWithAcc: result representation does not match its type"

    outRep Nothing v = Regular v
    outRep (Just (mk_rep, _)) v = Irregular $ mk_rep v Dense

    mkNonuniformWithAccRep (v, rep, dist_res)
      | isRegularDistResult dist_res = do
          let DistType _ _ t = distResType dist_res
              expectedShape = segmentsShape segments <> arrayShape t
          v_t <- lookupType v
          v_reshaped <-
            letExp "actual_regular_with_acc_res" . BasicOp $
              Reshape v (reshapeAll (arrayShape v_t) expectedShape)
          pure $ Regular v_reshaped
      | otherwise = do
          -- Back from rows to the flat data array.
          v_t <- lookupType v
          w <- arraySize 0 <$> lookupType (irregularD rep)
          v_flat <-
            letExp "withacc_res_flat" . BasicOp $
              Reshape v (reshapeAll (arrayShape v_t) (Shape [w]))
          pure $ Irregular $ rep {irregularD = v_flat}

    trType ::
      (VName -> Maybe Shape, VName -> Safety -> [SubExp] -> Maybe (Builder SOACS [SubExp])) ->
      TypeBase shape o ->
      TypeBase shape o
    trType sf (Acc acc _ ts)
      | Just shape <- fst sf acc =
          Acc acc shape ts
    trType _ t = t

    trParam ::
      (VName -> Maybe Shape, VName -> Safety -> [SubExp] -> Maybe (Builder SOACS [SubExp])) ->
      Param (TypeBase Shape o) ->
      Param (TypeBase Shape o)
    trParam sf = fmap $ trType sf

    trBody sf (Body dec stms res) =
      Body dec <$> collectStms_ (traverse_ onStm stms) <*> pure res
      where
        onStm (Let pat aux e) =
          addStm . Let (fmap (trType sf) pat) aux =<< trExp sf pat e

    trLam sf (Lambda params ret body) =
      Lambda (map (trParam sf) params) (map (trType sf) ret) <$> trBody sf body

    trSOAC sf = mapSOACM mapper
      where
        mapper =
          identitySOACMapper {mapOnSOACLambda = trLam sf}

    trExp sf _ (WithAcc acc_inputs lam) =
      WithAcc acc_inputs <$> trLam sf lam
    trExp sf (Pat [PatElem _ acc_t]) (BasicOp (UpdateAcc safety acc is ses)) = do
      case acc_t of
        Acc cert _ _
          | Just mk <- snd sf cert safety is -> do
              is' <- mk
              pure $ BasicOp $ UpdateAcc safety acc is' ses
        _ ->
          pure $ BasicOp $ UpdateAcc safety acc is ses
    trExp sf _ e = mapExpM mapper e
      where
        mapper =
          identityMapper
            { mapOnBody = \_ -> trBody sf,
              mapOnRetType = pure . trType sf,
              mapOnBranchType = pure . trType sf,
              mapOnFParam = pure . trParam sf,
              mapOnLParam = pure . trParam sf,
              mapOnOp = trSOAC sf
            }
