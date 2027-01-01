{-# LANGUAGE TypeFamilies #-}

module Futhark.AD.Fwd (fwdJVP) where

import Control.Monad
import Control.Monad.Identity
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Bifunctor (bimap, second)
import Data.Foldable
import Data.Functor.Product
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map qualified as M
import Data.Tuple (Solo (..), getSolo)
import Futhark.AD.Derivatives
import Futhark.AD.Shared
import Futhark.Analysis.PrimExp.Convert
import Futhark.Builder
import Futhark.Error (compilerLimitation)
import Futhark.IR.SOACS
import Futhark.Tools
import Futhark.Util (chunks, interleave, splitAt3, unterleave)

zeroExp :: Type -> Exp SOACS
zeroExp (Prim pt) =
  BasicOp $ SubExp $ Constant $ blankPrimValue pt
zeroExp (Array pt shape _) =
  BasicOp $ Replicate shape $ Constant $ blankPrimValue pt
zeroExp t = error $ "zeroExp: " ++ show t

class (ArrayShape s) => FromShape s where
  fromShape :: Shape -> s

instance FromShape Shape where
  fromShape = id

instance FromShape ExtShape where
  fromShape = fmap Free

tanType :: (FromShape s, Monoid o) => TypeBase s o -> ADM (TypeBase s o)
tanType (Acc acc ispace ts) = do
  acc_tan <- tangent acc
  tan_shape <- askShape
  pure $ Acc acc_tan (tan_shape <> ispace) ts
tanType t = do
  shape <- askShape
  pure $ arrayOf (Prim (elemType t)) (fromShape shape <> arrayShape t) o
  where
    o = case t of
      Array _ _ o' -> o'
      _ -> mempty

slocal' :: ADM a -> ADM a
slocal' = slocal id

slocal :: (RState -> RState) -> ADM a -> ADM a
slocal f m = do
  s <- get
  modify f
  a <- m
  modify $ \s' -> s' {stateTans = stateTans s}
  pure a

data RState = RState
  { stateTans :: M.Map VName VName,
    stateNameSource :: VNameSource
  }

data FEnv = FEnv
  { envTanShape :: Shape,
    envAttrs :: Attrs
  }

newtype ADM a = ADM (BuilderT SOACS (ReaderT FEnv (State RState)) a)
  deriving
    ( Functor,
      Applicative,
      Monad,
      MonadState RState,
      MonadReader FEnv,
      MonadFreshNames,
      HasScope SOACS,
      LocalScope SOACS
    )

instance MonadBuilder ADM where
  type Rep ADM = SOACS
  mkExpDecM pat e = ADM $ mkExpDecM pat e
  mkBodyM bnds res = ADM $ mkBodyM bnds res
  mkLetNamesM pat e = ADM $ mkLetNamesM pat e

  addStms = ADM . addStms
  collectStms (ADM m) = ADM $ collectStms m

instance MonadFreshNames (State RState) where
  getNameSource = gets stateNameSource
  putNameSource src = modify (\env -> env {stateNameSource = src})

askShape :: ADM Shape
askShape = ADM $ lift $ asks envTanShape

runADM :: (MonadFreshNames m) => Shape -> Attrs -> ADM a -> m a
runADM shape attrs (ADM m) =
  modifyNameSource $ \vn ->
    second stateNameSource $
      runState
        ( runReaderT
            (fst <$> runBuilderT m mempty)
            (FEnv shape attrs)
        )
        (RState mempty vn)

tanVName :: VName -> ADM VName
tanVName v = newVName (baseName v <> "_tan")

insertTan :: VName -> VName -> ADM ()
insertTan v v' =
  modify $ \env -> env {stateTans = M.insert v v' (stateTans env)}

class TanBuilder a where
  newTan :: a -> ADM a
  bundleNew :: a -> ADM (a, a)

bundleNewList :: (TanBuilder a) => [a] -> ADM [a]
bundleNewList = fmap (uncurry interleave . unzip) . mapM bundleNew

instance (FromShape s, Monoid o) => TanBuilder (PatElem (TypeBase s o)) where
  newTan (PatElem p t) = do
    p' <- tanVName p
    insertTan p p'
    t' <- tanType t
    pure $ PatElem p' t'
  bundleNew pe = do
    pe' <- newTan pe
    pure (pe, pe')

newTanPat :: (TanBuilder (PatElem t)) => Pat t -> ADM (Pat t)
newTanPat (Pat pes) = Pat <$> mapM newTan pes

bundleNewPat :: (TanBuilder (PatElem t)) => Pat t -> ADM (Pat t)
bundleNewPat (Pat pes) = Pat <$> bundleNewList pes

instance (FromShape s, Monoid o) => TanBuilder (Param (TypeBase s o)) where
  newTan (Param _ p t) = do
    PatElem p' t' <- newTan $ PatElem p t
    pure $ Param mempty p' t'
  bundleNew param = do
    param' <- newTan param
    pure (param, param')

instance (TanBuilder a, Tangent b) => TanBuilder (a, b) where
  newTan (p, x) = (,) <$> newTan p <*> tangent x
  bundleNew (p, x) = do
    p' <- newTan p
    x_tan <- tangent x
    pure ((p, x), (p', x_tan))

class Tangent a where
  tangent :: a -> ADM a
  bundleTan :: a -> ADM (a, a)

instance (FromShape s, Monoid o) => Tangent (TypeBase s o) where
  tangent = tanType
  bundleTan t = do
    t' <- tangent t
    pure (t, t')

bundleTangents :: (Tangent a) => [a] -> ADM [a]
bundleTangents = fmap (uncurry interleave . unzip) . mapM bundleTan

instance Tangent VName where
  tangent v = do
    maybeTan <- gets $ M.lookup v . stateTans
    case maybeTan of
      Just v_tan -> pure v_tan
      Nothing -> do
        t <- lookupType v
        when (isAcc t) $
          error $
            "Missing tangent for accumulator " <> prettyString v
        tan_shape <- askShape
        letExp (baseName v <> "_implicit_tan") $ zeroExp $ t `arrayOfShape` tan_shape
  bundleTan v = do
    v_tan <- tangent v
    pure (v, v_tan)

instance Tangent SubExp where
  tangent (Constant c) = do
    tan_shape <- askShape
    if tan_shape == mempty
      then pure $ constant $ blankPrimValue pt
      else letSubExp "const_implicit_tan" $ zeroExp $ Prim pt `arrayOfShape` tan_shape
    where
      pt = primValueType c
  tangent (Var v) = Var <$> tangent v
  bundleTan c@Constant {} = do
    c_tan <- tangent c
    pure (c, c_tan)
  bundleTan (Var v) = bimap Var Var <$> bundleTan v

instance Tangent SubExpRes where
  tangent (SubExpRes cs se) = SubExpRes cs <$> tangent se
  bundleTan (SubExpRes cs se) = bimap (SubExpRes cs) (SubExpRes cs) <$> bundleTan se

withTan ::
  SubExp ->
  (SubExp -> ADM (Exp SOACS)) ->
  ADM (Exp SOACS)
withTan x f = do
  shape <- askShape
  x_tan <- tangent x
  mapNest shape (MkSolo x_tan) (f . getSolo)

withTansI ::
  VName ->
  [SubExp] ->
  ([SubExp] -> VName -> [SubExp] -> ADM (Exp SOACS)) ->
  ADM (Exp SOACS)
withTansI x ys f = do
  shape <- askShape
  x_tan <- tangent x
  ys_tan <- mapM tangent ys
  if shape == mempty
    then f [] x_tan ys_tan
    else do
      let w = shapeSize 0 shape
      ys_tan_vs <- mapM asVName ys_tan
      iota_p <- newParam "iota_p" $ Prim int64
      x_tan_p <- newParam "x_tanp" . rowType =<< lookupType x_tan
      ys_tan_ps <- mapM (newParam "y_tanp" . rowType <=< lookupType) ys_tan_vs
      lam <- mkLambda (iota_p : x_tan_p : ys_tan_ps) $ do
        fmap (subExpsRes . pure) . letSubExp "tan"
          =<< f
            [Var $ paramName iota_p]
            (paramName x_tan_p)
            (map (Var . paramName) ys_tan_ps)
      iota_v <- letExp "iota" $ iota64 w
      Op . Screma w (iota_v : x_tan : ys_tan_vs) <$> mapSOAC lam

withTans ::
  PrimType ->
  SubExp ->
  SubExp ->
  (PrimExp VName -> PrimExp VName -> PrimExp VName) ->
  ADM (Exp SOACS)
withTans t x y f = do
  shape <- askShape
  x_tan <- tangent x
  y_tan <- tangent y
  mapNest shape (Pair (Identity x_tan) (Identity y_tan)) $ \xy -> do
    Pair (Identity x_tan_v) (Identity y_tan_v) <- traverse asVName xy
    toExp $ f (LeafExp x_tan_v t) (LeafExp y_tan_v t)

withAnyTans ::
  (Traversable f) =>
  f SubExp ->
  ([PrimExp VName] -> PrimExp VName) ->
  ADM (Exp SOACS)
withAnyTans xs f = do
  shape <- askShape
  xs_tan <- traverse tangent xs
  mapNest shape xs_tan $ \xs_tan' -> do
    xs_tan'' <- forM xs_tan' $ \se -> do
      ~(Prim t) <- subExpType se
      pure $ primExpFromSubExp t se
    toExp $ f $ toList xs_tan''

bindTanPat :: Pat Type -> StmAux () -> Exp SOACS -> ADM ()
bindTanPat pat_tan aux e = do
  attrs <- asks envAttrs
  auxing aux . attributing attrs . letBind pat_tan $ e

bindTan ::
  Pat Type ->
  StmAux () ->
  SubExp ->
  (SubExp -> ADM (Exp SOACS)) ->
  ADM ()
bindTan pat_tan aux x f = do
  bindTanPat pat_tan aux =<< withTan x f

bindTans ::
  Pat Type ->
  StmAux () ->
  PrimType ->
  SubExp ->
  SubExp ->
  (PrimExp VName -> PrimExp VName -> PrimExp VName) ->
  ADM ()
bindTans pat_tan aux t x y f = do
  bindTanPat pat_tan aux =<< withTans t x y f

basicFwd :: Pat Type -> StmAux () -> BasicOp -> ADM ()
basicFwd pat aux op = do
  pat_tan <- newTanPat pat
  case op of
    SubExp se -> do
      se_tan <- tangent se
      addStm $ Let pat_tan aux $ BasicOp $ SubExp se_tan
    Opaque opaqueop se -> do
      se_tan <- tangent se
      addStm $ Let pat_tan aux $ BasicOp $ Opaque opaqueop se_tan
    ArrayLit ses t -> do
      tan_shape <- askShape
      ses_tan <- mapM tangent ses
      if tan_shape == mempty
        then
          addStm $ Let pat_tan aux $ BasicOp $ ArrayLit ses_tan t
        else do
          pat_tan_tr <- letExp "pat_tan_tr" $ BasicOp $ ArrayLit ses_tan $ t `arrayOfShape` tan_shape
          pat_tan_tr_t <- lookupType pat_tan_tr
          let perm = rearrangeInverse $ vecPerm tan_shape pat_tan_tr_t
          addStm $ Let pat_tan aux $ BasicOp $ Rearrange pat_tan_tr perm
    UnOp unop x -> do
      let t = unOpType unop
          x_pe = primExpFromSubExp t x
          dx = pdUnOp unop x_pe
      bindTan pat_tan aux x $ \x_tan ->
        toExp $ primExpFromSubExp t x_tan ~*~ dx
    BinOp bop x y -> do
      let t = binOpType bop
      bindTans pat_tan aux t x y $ \x_tan y_tan ->
        let (wrt_x, wrt_y) =
              pdBinOp bop (primExpFromSubExp t x) (primExpFromSubExp t y)
         in x_tan ~*~ wrt_x ~+~ y_tan ~*~ wrt_y
    CmpOp {} -> do
      tan_shape <- askShape
      addStm $ Let pat_tan aux $ zeroExp $ Prim Bool `arrayOfShape` tan_shape
    ConvOp cop _
      | piecewiseConstant cop -> do
          tan_shape <- askShape
          let t = Prim $ snd $ convOpType cop
          addStm $ Let pat_tan aux $ zeroExp $ t `arrayOfShape` tan_shape
    ConvOp cop x ->
      bindTan pat_tan aux x $ \x_tan ->
        pure $ BasicOp $ ConvOp cop x_tan
    Assert {} -> do
      tan_shape <- askShape
      addStm $ Let pat_tan aux $ zeroExp $ Prim Unit `arrayOfShape` tan_shape
    Index arr slice -> do
      dims <- shapeDims <$> askShape
      arr_tan <- tangent arr
      let slice' = Slice $ map sliceDim dims <> unSlice slice
      if null dims || not (null (sliceDims slice))
        then addStm $ Let pat_tan aux $ BasicOp $ Index arr_tan slice'
        else do
          -- The tangent slice must be copied, because we might be updating the
          -- full tangent with an in-place update later.
          x_tan <- auxing aux $ letExp "index_tan" $ BasicOp $ Index arr_tan slice'
          addStm $ Let pat_tan aux $ BasicOp $ Replicate mempty $ Var x_tan
    Update safety arr slice se -> do
      dims <- shapeDims <$> askShape
      arr_tan <- tangent arr
      se_tan <- tangent se
      let slice' = Slice $ map sliceDim dims <> unSlice slice
      addStm $ Let pat_tan aux $ BasicOp $ Update safety arr_tan slice' se_tan
    Concat d (arr :| arrs) w -> do
      r <- shapeRank <$> askShape
      arr_tan <- tangent arr
      arrs_tans <- mapM tangent arrs
      addStm $ Let pat_tan aux $ BasicOp $ Concat (d + r) (arr_tan :| arrs_tans) w
    Manifest arr ds -> do
      r <- shapeRank <$> askShape
      arr_tan <- tangent arr
      addStm . Let pat_tan aux . BasicOp $
        Manifest arr_tan ([0 .. r - 1] ++ map (+ r) ds)
    Iota n _ _ it -> do
      shape <- askShape
      addStm . Let pat_tan aux . BasicOp $
        Replicate (shape <> Shape [n]) (intConst it 0)
    Replicate n x ->
      bindTan pat_tan aux x $ \x_tan ->
        pure $ BasicOp $ Replicate n x_tan
    Scratch t shape -> do
      tan_shape <- askShape
      addStm $ Let pat_tan aux $ BasicOp $ Scratch t $ shapeDims tan_shape <> shape
    Reshape arr reshape -> do
      shape <- askShape
      arr_tan <- tangent arr
      addStm $ Let pat_tan aux $ BasicOp $ Reshape arr_tan (newshapeInner shape reshape)
    Rearrange arr perm -> do
      r <- shapeRank <$> askShape
      arr_tan <- tangent arr
      addStm . Let pat_tan aux . BasicOp $
        Rearrange arr_tan ([0 .. r - 1] <> map (+ r) perm)
    _ -> error $ "basicFwd: Unsupported op " ++ prettyString op

fwdLambda :: Lambda SOACS -> ADM (Lambda SOACS)
fwdLambda (Lambda params _ body) = do
  params' <- bundleNewList params
  mkLambda params' $ bodyBind =<< fwdBody body

-- Differentiating a FlatMap lambda is mostly straightforward, except that we do
-- not care about the tangent of the size result. We must also take care to
-- reconstruct the return type, since we do not have facilities similar to
-- mkLambda for ExtLambdas. Finally, in the vector case (see Note [Forward-Mode
-- vector AD]) the tangent of a nonuniform result has the vector shape
-- outermost, but a FlatMap demands that the existential size come first, so we
-- must transpose it. It is transposed back outside the FlatMap; see 'fwdSOAC'.
fwdFlatMapLambda :: ExtLambda SOACS -> ADM (ExtLambda SOACS)
fwdFlatMapLambda (Lambda params rettype body) = do
  params' <- bundleNewList params
  (body', rettype') <- buildBody . localScope (scopeOfLParams params') $ do
    (meta_res, val_res) <- fmap (splitAt 2) <$> bodyBind =<< fwdBody body
    let (val_res_primal, val_res_tan) = unterleave val_res
        val_rettype = drop 1 rettype
    val_rettype_tan <- mapM tanType val_rettype
    (val_res_tan', val_rettype_tan') <-
      mapAndUnzipM pullExtDim $ zip3 val_rettype val_res_tan val_rettype_tan
    pure
      ( take 1 meta_res <> interleave val_res_primal val_res_tan',
        Prim int64 : interleave val_rettype val_rettype_tan'
      )
  pure $ Lambda params' rettype' body'
  where
    -- Put the existential size back in the outermost position.
    pullExtDim (t, res@(SubExpRes cs se), t_tan)
      | flatMapNonuniform t = do
          tan_shape <- askShape
          v <- pushTanShape 1 =<< asVName se
          pure
            ( SubExpRes cs $ Var v,
              rearrangeType (vecPerm tan_shape t_tan) t_tan
            )
      | otherwise = pure (res, t_tan)

fwdWithAccLambda :: [WithAccInput SOACS] -> Lambda SOACS -> ADM (Lambda SOACS)
fwdWithAccLambda inputs (Lambda params _ body) = do
  let (cert_params, acc_params) = splitAt (length inputs) params
  cert_params_tan <- replicateM (length inputs) $ newParam "acc_cert_tan" $ Prim Unit
  acc_params_tan <- zipWithM mkAccParam (map paramName cert_params_tan) inputs

  mkLambda (interleave cert_params cert_params_tan <> interleave acc_params acc_params_tan) $ do
    zipWithM_
      insertTan
      (map paramName (cert_params <> acc_params))
      (map paramName (cert_params_tan <> acc_params_tan))
    bodyBind =<< fwdBody body
  where
    mkAccParam c (shape, arrs, _) = do
      tan_shape <- askShape
      ts <- map (stripArray (shapeRank shape)) <$> mapM lookupType arrs
      newParam "acc_p_tan" $ Acc c (tan_shape <> shape) ts

fwdStreamLambda :: Int -> Lambda SOACS -> ADM (Lambda SOACS)
fwdStreamLambda num_accs (Lambda params _ body) = do
  tan_shape <- askShape
  let (chunk_params, acc_params, arr_params) = splitAt3 1 num_accs params
  acc_params' <- bundleNewList acc_params
  (arr_params', arr_params'_tan) <- mapAndUnzipM onArrParam arr_params
  let params' =
        chunk_params <> acc_params' <> interleave arr_params' arr_params'_tan
  mkLambda params' $ do
    zipWithM_ (trArrParamTan tan_shape) arr_params' arr_params'_tan
    (acc_res, map_res) <- fmap (splitAt (num_accs * 2)) . bodyBind =<< fwdBody body
    let (map_res_primal, map_res_tan) = unterleave map_res
    map_res_tan' <- mapM trMapResTan map_res_tan
    pure $ acc_res <> interleave map_res_primal map_res_tan'
  where
    -- Array parameters need to be treated specially as the chunk parameter
    -- must always be outermost.
    onArrParam p = do
      shape <- askShape
      (p', p_tan) <- bundleNew p
      let p_tan_t = paramType p_tan
      pure $
        if trivialVecPerm shape p_tan_t
          then (p', p_tan)
          else (p', p_tan {paramDec = rearrangeType (vecPerm shape p_tan_t) p_tan_t})

    -- Put the tangent shape back in the outermost position.
    trArrParamTan tan_shape p p_tan
      | trivialVecPerm tan_shape $ paramType p_tan = pure ()
      | otherwise = do
          let perm = rearrangeInverse $ vecPerm tan_shape $ paramType p_tan
          v <-
            letExp (baseName (paramName p_tan)) . BasicOp $
              Rearrange (paramName p_tan) perm
          insertTan (paramName p) v

    -- Put the chunk size back in the outermost position.
    trMapResTan (SubExpRes cs ~(Var v)) =
      SubExpRes cs . Var <$> pushTanShape 1 v

-- | Move the vector dimensions of a tangent past the given number of outer
-- dimensions.
pushTanShape :: Int -> VName -> ADM VName
pushTanShape k v = do
  tan_shape <- askShape
  v_t <- lookupType v
  if trivialVecPerm tan_shape v_t
    then pure v
    else do
      let perm = vecPermPast k tan_shape v_t
      letExp (baseName v <> "_tr") $ BasicOp $ Rearrange v perm

-- | The arrays interleaved with their tangents, for a SOAC that iterates over
-- the given number of outer dimensions of the arrays.
soacInputsWithTangents :: Int -> [VName] -> ADM [VName]
soacInputsWithTangents k xs = do
  xs_tans <- mapM (pushTanShape k <=< tangent) xs
  pure $ interleave xs xs_tans

-- | Add tangents to the pattern of a SOAC. The SOAC produces the tangent of
-- each result with the vector dimensions after the given number of outer
-- dimensions. The tangents for which that number is not zero are bound to
-- fresh names, which are returned along with the patterns they must be
-- rearranged into by 'bindSoacTans'.
soacResPat :: [Int] -> Pat Type -> ADM (Pat Type, [(Pat Type, VName, [Int])])
soacResPat ks (Pat pes) = do
  pes_tan <- mapM newTan pes
  bimap (Pat . interleave pes) mconcat . unzip <$> zipWithM tweakPatElem ks pes_tan
  where
    tweakPatElem k pe@(PatElem v v_t) = do
      tan_shape <- askShape
      if k == 0 || trivialVecPerm tan_shape v_t
        then pure (pe, [])
        else do
          let perm = vecPermPast k tan_shape v_t
          v' <- newName v
          pure
            ( PatElem v' $ rearrangeType perm v_t,
              [(Pat [pe], v', rearrangeInverse perm)]
            )

bindSoacTans :: [(Pat Type, VName, [Int])] -> ADM ()
bindSoacTans = mapM_ $ \(pat, v, perm) -> letBind pat $ BasicOp $ Rearrange v perm

fwdSOAC :: Pat Type -> StmAux () -> SOAC SOACS -> ADM ()
fwdSOAC pat aux (Screma size xs (ScremaForm f scs reds post_lam)) = do
  (pat', to_transpose) <-
    soacResPat (replicate (redResults reds) 0 <> repeat 1) pat
  xs' <- soacInputsWithTangents 1 xs
  f' <- fwdLambda f
  scs' <- mapM fwdScan scs
  reds' <- mapM fwdRed reds
  post_lam' <- fwdLambda post_lam
  addStm $ Let pat' aux $ Op $ Screma size xs' $ ScremaForm f' scs' reds' post_lam'
  bindSoacTans to_transpose
  where
    zeroTans lam =
      mapM (letSubExp "zero" . zeroExp <=< tanType) $ lambdaReturnType lam

    fwdScan :: Scan SOACS -> ADM (Scan SOACS)
    fwdScan sc = do
      op' <- fwdLambda $ scanLambda sc
      neutral_tans <- zeroTans $ scanLambda sc
      pure $
        Scan
          { scanNeutral = scanNeutral sc `interleave` neutral_tans,
            scanLambda = op'
          }
    fwdRed :: Reduce SOACS -> ADM (Reduce SOACS)
    fwdRed red = do
      op' <- fwdLambda $ redLambda red
      neutral_tans <- zeroTans $ redLambda red
      pure $
        Reduce
          { redComm = redComm red,
            redLambda = op',
            redNeutral = redNeutral red `interleave` neutral_tans
          }
fwdSOAC pat aux (Stream size xs accs lam) = do
  (pat', to_transpose) <-
    soacResPat (replicate (length accs) 0 <> repeat 1) pat
  lam' <- fwdStreamLambda (length accs) lam
  xs' <- soacInputsWithTangents 1 xs
  accs_tan <- mapM (letSubExp "zero" . zeroExp <=< tanType <=< subExpType) accs
  let accs' = interleave accs accs_tan
  addStm $ Let pat' aux $ Op $ Stream size xs' accs' lam'
  bindSoacTans to_transpose
fwdSOAC pat aux (Hist w arrs ops bucket_fun) = do
  -- TODO: this is probably not very efficient in the vector case as we end up
  -- with a dreadful update operator that involves arrays.
  (pat', to_transpose) <- soacResPat (concatMap opRanks ops) pat
  ops' <- mapM fwdHist ops
  bucket_fun' <- fwdHistBucket bucket_fun
  arrs' <- soacInputsWithTangents 1 arrs
  addStm $ Let pat' aux $ Op $ Hist w arrs' ops' bucket_fun'
  bindSoacTans to_transpose
  where
    opRanks op = replicate (length (histDest op)) (shapeRank (histShape op))
    n_indices = sum $ map (shapeRank . histShape) ops
    fwdBodyHist (Body _ stms res) = buildBody_ $ do
      mapM_ fwdStm stms
      let (res_is, res_vs) = splitAt n_indices res
      (res_is ++) <$> bundleTangents res_vs
    fwdHistBucket (Lambda params _ body) = do
      params' <- bundleNewList params
      mkLambda params' $ bodyBind =<< fwdBodyHist body

    fwdHist :: HistOp SOACS -> ADM (HistOp SOACS)
    fwdHist (HistOp shape rf dest nes op) = do
      dest' <- soacInputsWithTangents (shapeRank shape) dest
      nes_tan <- mapM (letSubExp "zero" . zeroExp <=< tanType) $ lambdaReturnType op
      op' <- fwdLambda op
      pure $
        HistOp
          { histShape = shape,
            histRaceFactor = rf,
            histDest = dest',
            histNeutral = interleave nes nes_tan,
            histOp = op'
          }
fwdSOAC pat aux (WithVJP args lam _) = do
  -- You have a custom adjoint? Too bad we are in tangent land.
  (mapM_ fwdStm <=< runBuilder_) $ do
    lam_res <- auxing aux $ eLambda lam $ map eSubExp args
    forM (zip (patNames pat) lam_res) $ \(v, SubExpRes cs se) ->
      certifying cs $ letBindNames [v] $ BasicOp $ SubExp se
fwdSOAC (Pat pes) aux (FlatMap w arrs lam) = do
  -- We do not bother to create tangents for the metadata part of the result.
  let (meta_pes, val_pes) = splitAt 4 pes
  (Pat val_pes', to_transpose) <- soacResPat (repeat 1) $ Pat val_pes
  let pat' = Pat $ meta_pes <> val_pes'
  arrs' <- soacInputsWithTangents 1 arrs
  lam' <- fwdFlatMapLambda lam
  addStm $ Let pat' aux $ Op $ FlatMap w arrs' lam'
  bindSoacTans to_transpose
fwdSOAC _ _ JVP {} =
  error "fwdSOAC: nested JVP not allowed."
fwdSOAC _ _ VJP {} =
  error "fwdSOAC: nested VJP not allowed."

fwdStm :: Stm SOACS -> ADM ()
fwdStm (Let pat aux (BasicOp (UpdateAcc safety acc i x))) = do
  pat_tan <- newTanPat pat
  addStm $ Let pat aux $ BasicOp $ UpdateAcc safety acc i x
  addStm . Let pat_tan aux <=< withTansI acc x $ \is acc_tan x_tan' -> do
    pure $ BasicOp $ UpdateAcc safety acc_tan (is <> i) x_tan'
fwdStm stm@(Let pat aux (BasicOp e)) = do
  -- XXX: this has to be too naive.
  unless (any isAcc $ patTypes pat) $ addStm stm
  basicFwd pat aux e
fwdStm stm@(Let pat aux (Apply f args _ _))
  | Just (ret, argts) <- M.lookup f builtInFunctions = do
      addStm stm
      pat_tan <- newTanPat pat
      let arg_pes = zipWith primExpFromSubExp argts (map fst args)
      case pdBuiltin f arg_pes of
        Nothing ->
          error $ "No partial derivative defined for builtin function: " ++ prettyString f
        Just derivs -> do
          let convertTo tt e
                | e_t == tt = e
                | otherwise =
                    case (tt, e_t) of
                      (IntType tt', IntType ft) -> ConvOpExp (SExt ft tt') e
                      (FloatType tt', FloatType ft) -> ConvOpExp (FPConv ft tt') e
                      (Bool, FloatType ft) -> ConvOpExp (FToB ft) e
                      (FloatType tt', Bool) -> ConvOpExp (BToF tt') e
                      (FloatType tt', IntType ft) -> ConvOpExp (SIToFP ft tt') e
                      _ -> error $ "fwdStm.convertTo: " ++ prettyString (f, tt, e_t)
                where
                  e_t = primExpType e

          bindTanPat pat_tan aux <=< withAnyTans (map fst args) $
            \arg_tans' ->
              foldl1 (~+~) $ zipWith (~*~) (map (convertTo ret) arg_tans') derivs
  | otherwise =
      compilerLimitation "Cannot differentiate non-inlined functions."
fwdStm (Let pat aux (Match ses cases defbody (MatchDec ret ifsort))) = do
  cases' <- slocal' $ mapM (traverse fwdBody) cases
  defbody' <- slocal' $ fwdBody defbody
  pat' <- bundleNewPat pat
  ret' <- bundleTangents ret
  addStm $ Let pat' aux $ Match ses cases' defbody' $ MatchDec ret' ifsort
fwdStm (Let pat aux (Loop val_pats loop@(WhileLoop v) body)) = do
  val_pats' <- bundleNewList val_pats
  pat' <- bundleNewPat pat
  body' <-
    localScope (scopeOfFParams (map fst val_pats') <> scopeOfLoopForm loop) . slocal' $
      fwdBody body
  addStm $ Let pat' aux $ Loop val_pats' (WhileLoop v) body'
fwdStm (Let pat aux (Loop val_pats loop@(ForLoop i it bound) body)) = do
  pat' <- bundleNewPat pat
  val_pats' <- bundleNewList val_pats
  body' <-
    localScope (scopeOfFParams (map fst val_pats') <> scopeOfLoopForm loop) . slocal' $
      fwdBody body
  addStm $ Let pat' aux $ Loop val_pats' (ForLoop i it bound) body'
fwdStm (Let pat aux (WithAcc inputs lam)) = do
  inputs_tan <- forM inputs $ \(shape, arrs, op) -> do
    arrs_tan <- mapM tangent arrs
    tan_shape <- askShape
    op' <- case op of
      Nothing -> pure Nothing
      Just (op_lam, nes) -> do
        -- We assume that op_lam has unit partial derivatives (i.e., is some
        -- kind of addition). This is the case for all WithAccs produced by VJP.
        -- The operator takes one index per dimension of the index space of the
        -- tangent accumulator, which includes the vector dimensions.
        op_lam' <-
          accAddLambda
            (shapeRank tan_shape + shapeRank shape)
            (lambdaReturnType op_lam)
        pure $ Just (op_lam', nes)
    pure (tan_shape <> shape, arrs_tan, op')
  -- The arrays of each input are followed by those of its tangent. The other
  -- results are each followed by their tangent.
  let num_arrs = map (\(_, arrs, _) -> length arrs) inputs
      (acc_pes, other_pes) = splitAt (sum num_arrs) $ patElems pat
  acc_pes' <-
    forM (chunks num_arrs acc_pes) $
      fmap (uncurry (<>) . unzip) . mapM bundleNew
  other_pes' <- bundleNewList other_pes
  let pat' = Pat $ concat acc_pes' <> other_pes'
  lam' <- fwdWithAccLambda inputs lam
  addStm $ Let pat' aux $ WithAcc (interleave inputs inputs_tan) lam'
fwdStm (Let pat aux (Op soac)) = fwdSOAC pat aux soac

fwdBody :: Body SOACS -> ADM (Body SOACS)
fwdBody (Body _ stms res) = buildBody_ $ do
  mapM_ fwdStm stms
  bundleTangents res

fwdBodyTansLast :: Body SOACS -> ADM (Body SOACS)
fwdBodyTansLast (Body _ stms res) = buildBody_ $ do
  mapM_ fwdStm stms
  (res <>) <$> mapM tangent res

fwdJVP ::
  (MonadFreshNames m) =>
  Scope SOACS ->
  Shape ->
  Attrs ->
  Lambda SOACS ->
  m (Lambda SOACS)
fwdJVP scope shape attrs (Lambda params _ body) =
  runADM shape attrs . localScope scope $ do
    params_tan <- mapM newTan params
    mkLambda (params <> params_tan) $
      bodyBind =<< fwdBodyTansLast body

-- Note [Forward-Mode vector AD]
--
-- An primal variable of type 't' has a tangent of type '[tan_shape]t', where
-- 'tan_shape' is the vector shape (which may be empty in the non-vector case).
-- This requires some care for SOACs, which always map across the outermost
-- dimension: basically we have to transpose the inputs and the outputs.
