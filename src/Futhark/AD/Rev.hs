{-# LANGUAGE TypeFamilies #-}

-- Naming scheme:
--
-- An adjoint-related object for "x" is named "x_adj".  This means
-- both actual adjoints and statements.
--
-- Do not assume "x'" means anything related to derivatives.
module Futhark.AD.Rev (revVJP) where

import Control.Monad
import Data.List (transpose)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map qualified as M
import Data.Tuple
import Futhark.AD.Derivatives
import Futhark.AD.Rev.Acc
import Futhark.AD.Rev.Loop
import Futhark.AD.Rev.Monad
import Futhark.AD.Rev.SOAC
import Futhark.AD.Shared
import Futhark.Analysis.PrimExp.Convert
import Futhark.Builder
import Futhark.Error (compilerLimitation)
import Futhark.IR.SOACS
import Futhark.Tools
import Futhark.Transform.Rename
import Futhark.Transform.Substitute
import Futhark.Util (takeLast)

patName :: Pat Type -> ADM VName
patName (Pat [pe]) = pure $ patElemName pe
patName pat = error $ "Expected single-element pattern: " ++ prettyString pat

-- The vast majority of BasicOps require no special treatment in the forward
-- pass and produce one value (and hence one adjoint). We deal with that case
-- here. The action produces the return sweep from the adjoint. It is skipped
-- when the adjoint is statically known to be zero. This is not just an
-- optimisation; it also helps avoid multiplying a zero adjoint with an infinity
-- (which would produce NaN). The issue is that a zero adjoint is really more
-- like a "null" value, but that is not how it is treated by IEEE arithmetic.
commonBasicOp :: Pat Type -> StmAux () -> BasicOp -> ADM () -> (VName -> ADM ()) -> ADM ()
commonBasicOp pat aux op m f = do
  addStm $ Let pat aux $ BasicOp op
  m
  pat_adj <- lookupAdj =<< patName pat
  case pat_adj of
    AdjZero {} -> pure ()
    _ -> returnSweepCode . f =<< adjVal pat_adj

-- | A rebinding of the 'SubExp' that depends on the given certificates. This is
-- is necessary whenever adjoint code depends on primal certificates (in
-- particular, updates that arise from indexing).
certifiedSubExp :: Certs -> SubExp -> ADM SubExp
certifiedSubExp cs se
  | cs == mempty = pure se
  | otherwise = do
      v <- newVName "certified"
      certifying cs $ letBindNames [v] $ BasicOp $ SubExp se
      pure $ Var v

diffBasicOp :: Pat Type -> StmAux () -> BasicOp -> ADM () -> ADM ()
diffBasicOp pat aux e m =
  case e of
    CmpOp {} ->
      noContribs
    --
    ConvOp op _
      | piecewiseConstant op ->
          noContribs
    ConvOp op x ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        adj_shape <- askShape

        contrib <- letExp "convop_contrib" <=< mapNest adj_shape (MkSolo (Var pat_adj)) $
          \(MkSolo pat_adj') ->
            pure $ BasicOp $ ConvOp (flipConvOp op) pat_adj'

        updateSubExpAdj x contrib
    --
    UnOp op x ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        let t = unOpType op

        adj_shape <- askShape

        contrib <- letExp "unop_contrib" <=< mapNest adj_shape (MkSolo (Var pat_adj)) $
          \(MkSolo pat_adj') ->
            toExp $ primExpFromSubExp t pat_adj' ~*~ pdUnOp op (primExpFromSubExp t x)

        updateSubExpAdj x contrib
    --
    BinOp op x y ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        let t = binOpType op
            (wrt_x, wrt_y) =
              pdBinOp op (primExpFromSubExp t x) (primExpFromSubExp t y)

        adj_shape <- askShape

        adj_x <- letExp "binop_x_adj"
          <=< mapNest adj_shape (MkSolo (Var pat_adj))
          $ \(MkSolo pat_adj') ->
            let pat_adj'' = primExpFromSubExp t pat_adj'
             in toExp $ pat_adj'' ~*~ wrt_x

        adj_y <- letExp "binop_y_adj"
          <=< mapNest adj_shape (MkSolo (Var pat_adj))
          $ \(MkSolo pat_adj') ->
            let pat_adj'' = primExpFromSubExp t pat_adj'
             in toExp $ pat_adj'' ~*~ wrt_y

        updateSubExpAdj x adj_x
        updateSubExpAdj y adj_y
    --
    SubExp se ->
      commonBasicOp pat aux e m $ updateSubExpAdj se
    --
    Assert {} ->
      noContribs
    --
    ArrayVal {} ->
      noContribs
    --
    ArrayLit elems _ ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        t <- lookupType pat_adj
        -- See Note [Aliases of Adjoints].
        forM_ (zip [(0 :: Int64) ..] elems) $ \(i, se) -> do
          slice <- vecSlice t [DimFix (constant i)]
          updateSubExpAdj se <=< copyIfArray <=< letExp "elem_adj" $
            BasicOp $
              Index pat_adj slice
    --
    Index arr slice ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        slice' <- traverse (certifiedSubExp (stmAuxCerts aux)) slice
        void $ updateAdjSlice slice' arr pat_adj
    FlatIndex {} -> error "FlatIndex not handled by AD yet."
    FlatUpdate {} -> error "FlatUpdate not handled by AD yet."
    --
    Opaque _ se ->
      commonBasicOp pat aux e m $ updateSubExpAdj se
    --
    Reshape arr newshape ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        adj_shape <- askShape
        arr_shape <- arrayShape <$> lookupType arr
        void $
          updateAdj arr <=< letExp "adj_reshape" . BasicOp $
            Reshape pat_adj . newshapeInner adj_shape $
              reshapeAll (newShape newshape) arr_shape
    --
    Rearrange arr perm ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        r <- shapeRank <$> askShape
        void . updateAdj arr <=< letExp "adj_rearrange" . BasicOp $
          Rearrange pat_adj ([0 .. r - 1] <> map (+ r) (rearrangeInverse perm))
    --
    Replicate (Shape []) (Var se) ->
      commonBasicOp pat aux e m $ void . updateAdj se
    --
    Replicate (Shape ns) x ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        adj_shape <- askShape
        x_t <- subExpType x
        lam <- addLambda x_t
        ne <- letSubExp "zero" $ zeroExp x_t
        n <- letSubExp "rep_size" =<< foldBinOp (Mul Int64 OverflowUndef) (intConst Int64 1) ns
        reduce <- reduceSOAC [Reduce Commutative lam [ne]]

        contrib <- letExp "rep_contrib" <=< mapNest adj_shape (MkSolo (Var pat_adj)) $
          \(MkSolo pat_adj') -> do
            pat_adj_v <- asVName pat_adj'
            -- Flatten the replicated dimensions into a single dimension that we
            -- can reduce across.
            pat_adj_flat <-
              letExp (baseName pat_adj <> "_flat") . BasicOp . Reshape pat_adj_v $
                reshapeAll (Shape ns <> arrayShape x_t) (Shape $ n : arrayDims x_t)
            pure $ Op $ Screma n [pat_adj_flat] reduce

        updateSubExpAdj x contrib
    --
    Concat d (arr :| arrs) _ ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        let sliceAdj _ [] = pure []
            sliceAdj start (v : vs) = do
              v_t <- lookupType v
              pat_adj_t <- lookupType pat_adj
              r <- shapeRank <$> askShape
              let w = arraySize d v_t
                  slice = DimSlice start w (intConst Int64 1)
              pat_adj_slice <-
                letExp (baseName pat_adj <> "_slice") $
                  BasicOp $
                    Index pat_adj (sliceAt pat_adj_t (r + d) [slice])
              start' <- letSubExp "start" $ BasicOp $ BinOp (Add Int64 OverflowUndef) start w
              slices <- sliceAdj start' vs
              pure $ pat_adj_slice : slices

        slices <- sliceAdj (intConst Int64 0) $ arr : arrs

        -- See Note [Aliases of Adjoints].
        zipWithM_ updateAdj (arr : arrs) =<< mapM copyIfArray slices
    --
    Manifest se _ ->
      commonBasicOp pat aux e m $ void . updateAdj se
    --
    Scratch {} ->
      noContribs
    --
    Iota {} ->
      noContribs
    --
    Update safety arr slice v ->
      commonBasicOp pat aux e m $ \pat_adj -> do
        adj_shape <- askShape
        let adj_slice = Slice $ map sliceDim (shapeDims adj_shape) ++ unSlice slice
        v_adj <- letExp "update_val_adj" $ BasicOp $ Index pat_adj adj_slice
        -- See Note [Aliases of Adjoints].
        v_adj_copy <- copyIfArray v_adj
        updateSubExpAdj v v_adj_copy
        v_adj_t <- lookupType v_adj
        zeroes <- letSubExp "update_zero" $ zeroExp v_adj_t
        void $
          updateAdj arr
            =<< letExp "update_src_adj" (BasicOp $ Update safety pat_adj adj_slice zeroes)
    UpdateAcc safety acc is vs ->
      diffUpdateAcc pat aux safety acc is vs m
    --
    UserParam {} ->
      noContribs
  where
    noContribs = commonBasicOp pat aux e m $ const $ pure ()

vjpOps :: VjpOps
vjpOps =
  VjpOps
    { vjpLambda = diffLambda,
      vjpStm = diffStm,
      vjpBody = diffBody
    }

diffStm :: Stm SOACS -> ADM () -> ADM ()
diffStm (Let pat aux (BasicOp e)) m =
  diffBasicOp pat aux e m
diffStm stm@(Let pat _ (Apply f args _ _)) m
  | Just (ret, argts) <- M.lookup f builtInFunctions = do
      addStm stm
      m

      pat_adj <- lookupAdjVal =<< patName pat
      let arg_pes = zipWith primExpFromSubExp argts (map fst args)
          convert ft tt
            | ft == tt = id
          convert (IntType ft) (IntType tt) = ConvOpExp (SExt ft tt)
          convert (FloatType ft) (FloatType tt) = ConvOpExp (FPConv ft tt)
          convert Bool (FloatType tt) = ConvOpExp (BToF tt)
          convert (FloatType ft) Bool = ConvOpExp (FToB ft)
          convert (FloatType ft) (IntType tt) = ConvOpExp (FPToSI ft tt)
          convert ft tt = error $ "diffStm.convert: " ++ prettyString (f, ft, tt)

      adj_shape <- askShape

      contribs <-
        case pdBuiltin f arg_pes of
          Nothing ->
            error $ "No partial derivative defined for builtin function: " ++ prettyString f
          Just derivs ->
            forM (zip derivs argts) $ \(deriv, argt) ->
              letExp "apply_contrib" <=< mapNest adj_shape (MkSolo (Var pat_adj)) $
                \(MkSolo pat_adj') ->
                  toExp $ convert ret argt $ primExpFromSubExp ret pat_adj' ~*~ deriv

      zipWithM_ updateSubExpAdj (map fst args) contribs
  | otherwise =
      compilerLimitation "Cannot differentiate non-inlined functions."
diffStm stm@(Let pat _ (Match ses cases defbody _)) m = do
  addStm stm
  m
  returnSweepCode $ do
    let cases_free = map freeIn cases
        defbody_free = freeIn defbody
        branches_free = namesToList $ mconcat $ defbody_free : cases_free

    adjs <- mapM lookupAdj $ patNames pat

    cases_adj <- mapM (traverse $ diffBodyChanges adjs branches_free) cases
    defbody_adj <- diffBodyChanges adjs branches_free defbody

    branches_free_adj <-
      ( pure . takeLast (length branches_free)
          <=< letTupExp "branch_adj"
          <=< renameExp
      )
        =<< eMatch ses (map (fmap $ pure . fst) cases_adj) (pure $ fst defbody_adj)

    -- Only the adjoints that some branch changes are updated. The others keep
    -- their adjoint from before the Match, which may be zero, and their results
    -- from the Match are dead and later removed by the simplifier.
    let changed =
          map or $ transpose $ map snd $ defbody_adj : map caseBody cases_adj
        changed_adjs =
          map fst $ filter snd $ zip (zip branches_free branches_free_adj) changed

    -- See Note [Array Adjoints of Match]
    num_arrays <- length . filter ((> 0) . arrayRank) <$> mapM (lookupType . snd) changed_adjs
    forM_ changed_adjs $ \(v, v_adj) ->
      insAdj v =<< if num_arrays > 1 then copyIfArray v_adj else pure v_adj
diffStm (Let pat aux (Op soac)) m =
  -- We add the attributes from 'aux' to every SOAC (but only SOAC) produced. We
  -- could do this on *every* stm, but it would be very verbose.
  censorStms (fmap addAttrs) $ vjpSOAC vjpOps pat aux soac m
  where
    addAttrs stm
      | Op _ <- stmExp stm =
          attribute (stmAuxAttrs aux) stm
      | otherwise = stm
diffStm (Let pat aux loop@Loop {}) m =
  diffLoop diffStms pat aux loop m
-- See Note [Adjoints of accumulators]
diffStm (Let pat aux (WithAcc inputs lam)) m =
  diffWithAcc vjpOps pat aux inputs lam m

diffStms :: Stms SOACS -> ADM ()
diffStms all_stms
  | Just (stm, stms) <- stmsHead all_stms = do
      (subst, copy_stms) <- copyConsumedArrsInStm stm
      let (stm', stms') = substituteNames subst (stm, stms)
      diffStms copy_stms >> diffStm stm' (diffStms stms')
      forM_ (M.toList subst) $ \(from, to) ->
        setAdj from =<< lookupAdj to
  | otherwise =
      pure ()

-- | Preprocess statements before differentiating.
-- For now, it's just stripmining.
preprocess :: Stms SOACS -> ADM (Stms SOACS)
preprocess = stripmineStms

-- | Like 'diffBody', but also says, for each variable whose adjoint is
-- requested, whether the body changes that adjoint.
diffBodyChanges :: [Adj] -> [VName] -> Body SOACS -> ADM (Body SOACS, [Bool])
diffBodyChanges res_adjs get_adjs_for (Body () stms res) = subAD $
  subSubsts $ do
    let onResult (SubExpRes _ (Constant _)) _ = pure ()
        onResult _ AdjZero {} = pure ()
        onResult (SubExpRes _ (Var v)) v_adj = void $ updateAdj v =<< adjVal v_adj
    initial_adjs <- mapM lookupAdj get_adjs_for
    ((adjs, changes), stms') <- collectStms $ do
      zipWithM_ onResult (takeLast (length res_adjs) res) res_adjs
      diffStms =<< preprocess stms
      final_adjs <- mapM lookupAdj get_adjs_for
      adjs <- mapM adjVal final_adjs
      pure (adjs, zipWith (/=) initial_adjs final_adjs)
    pure (Body () stms' $ res <> varsRes adjs, changes)

diffBody :: [Adj] -> [VName] -> Body SOACS -> ADM (Body SOACS)
diffBody res_adjs get_adjs_for = fmap fst . diffBodyChanges res_adjs get_adjs_for

diffLambda :: [Adj] -> [VName] -> Lambda SOACS -> ADM (Lambda SOACS)
diffLambda res_adjs get_adjs_for (Lambda params _ body) =
  mkLambda params $ do
    res <- bodyBind =<< diffBody res_adjs get_adjs_for body
    pure $ takeLast (length get_adjs_for) res

revVJP ::
  (MonadFreshNames m) =>
  Scope SOACS ->
  Shape ->
  Attrs ->
  Lambda SOACS ->
  m (Lambda SOACS)
revVJP scope shape attrs (Lambda params ts body) = do
  runADM shape attrs . localScope (scope <> scopeOfLParams params) $ do
    adj_shape <- askShape
    params_adj <- forM (zip (map resSubExp (bodyResult body)) ts) $ \(se, t) ->
      Param mempty
        <$> maybe (newVName "const_res_adj") adjVName (subExpVar se)
        <*> pure (t `arrayOfShape` adj_shape)

    body' <-
      localScope (scopeOfLParams params_adj) $
        diffBody
          (map adjFromParam params_adj)
          (map paramName params)
          body

    pure $ Lambda (params ++ params_adj) (ts <> map paramType params) body'

-- Note [Aliases of Adjoints]
--
-- Adjoints for primal arrays are often arrays (sometimes accumulators), and it
-- is easy to get in trouble when they alias each other. Consider a primal
-- concatenation:
--
--     let cs = concat(as,bs)
--
-- Semantically, the adjoints of `as` and `bs` ought to just be slices of the
-- adjoint of `cs`, but then they are aliased, and if we later perform in-place
-- updates on them (which is common), then we will get use-after-consume errors.
-- If we had some kind of "consuming split" operation, then we could use that.
-- Instead, we establish the principle that a statement never gives different
-- variables adjoints that alias each other.
