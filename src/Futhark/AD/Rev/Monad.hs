{-# LANGUAGE TypeFamilies #-}

-- Naming scheme:
--
-- An adjoint-related object for "x" is named "x_adj".  This means
-- both actual adjoints and statements.
--
-- Do not assume "x'" means anything related to derivatives.
module Futhark.AD.Rev.Monad
  ( ADM,
    RState (..),
    REnv,
    runADM,
    Adj (..),
    InBounds (..),
    Sparse (..),
    askShape,
    adjFromParam,
    adjFromVar,
    lookupAdj,
    lookupAdjVal,
    withNonzeroAdj,
    adjVal,
    updateAdj,
    updateSubExpAdj,
    updateAdjSlice,
    updateAdjIndex,
    updateAdjIndices,
    setAdj,
    insAdj,
    adjsReps,
    --
    copyIfArray,
    copyConsumedArrsInStm,
    copyConsumedArrsInBody,
    addSubstitution,
    returnSweepCode,
    --
    adjVName,
    subAD,
    noAdjsFor,
    subSubsts,
    isActive,
    --
    oneExp,
    zeroExp,
    zeroArray,
    unitAdjOfType,
    addLambda,
    vecOpExp,
    --
    VjpOps (..),
    --
    setLoopTape,
    lookupLoopTape,
    substLoopTape,
    renameLoopTape,
    --
    locallyNonvector,
    vecToInner,
    vecSlice,
    withOperatorAccs,
    isOperatorAcc,
    withAcc,
    withAccInput,
  )
where

import Control.Monad
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Bifunctor (second)
import Data.Map qualified as M
import Data.Maybe
import Futhark.AD.Shared
import Futhark.Analysis.Alias qualified as Alias
import Futhark.Analysis.PrimExp.Convert
import Futhark.Builder
import Futhark.IR.Aliases (consumedInStms)
import Futhark.IR.Prop.Aliases
import Futhark.IR.SOACS
import Futhark.Tools hiding (withAcc)
import Futhark.Transform.Substitute
import Futhark.Util (chunks)

zeroExp :: Type -> Exp rep
zeroExp (Prim pt) =
  BasicOp $ SubExp $ Constant $ blankPrimValue pt
zeroExp (Array pt shape _) =
  BasicOp $ Replicate shape $ Constant $ blankPrimValue pt
zeroExp t = error $ "zeroExp: " ++ prettyString t

onePrim :: PrimType -> PrimValue
onePrim (IntType it) = IntValue $ intValue it (1 :: Int)
onePrim (FloatType ft) = FloatValue $ floatValue ft (1 :: Double)
onePrim Bool = BoolValue True
onePrim Unit = UnitValue

oneExp :: Type -> Exp rep
oneExp (Prim t) = BasicOp $ SubExp $ constant $ onePrim t
oneExp (Array pt shape _) =
  BasicOp $ Replicate shape $ Constant $ onePrim pt
oneExp t = error $ "oneExp: " ++ prettyString t

-- | Whether t'Sparse' should check bounds or assume they are correct.
-- The latter results in simpler code.
data InBounds
  = -- | If a SubExp is provided, it references a boolean that is true
    -- when in-bounds.
    CheckBounds (Maybe SubExp)
  | -- | Assume that these are always in-bounds.
    AssumeBounds
  | -- | Dynamically these will always fail, so don't bother
    -- generating code for the update.  This is only needed to ensure
    -- a consistent representation of sparse Jacobians.
    OutOfBounds
  deriving (Eq, Ord, Show)

-- | A symbolic representation of an array that is all zeroes, except
-- at certain indexes.
data Sparse = Sparse
  { -- | The full shape of the array (including any vector dimensions, which are
    -- stored in sparseVecDims).
    sparseShape :: Shape,
    -- | Element type of the array.
    sparseType :: PrimType,
    -- | Number of leading dimensions that are \"vector\" dimensions, due to
    -- vector AD. These are not indexed by the sparse index, but are present in
    -- the values. When zero, this is the ordinary non-vector case. This is
    -- equivalent to the rank of `askShape`, but it is convenient to store it
    -- here as well.
    sparseVecDims :: Int,
    -- | Locations and values of nonzero values.  Indexes may be
    -- negative, in which case the value is ignored (unless
    -- 'AssumeBounds' is used).
    sparseIdxVals :: [(InBounds, SubExp, SubExp)]
  }
  deriving (Eq, Ord, Show)

-- | The adjoint of a variable.
data Adj
  = AdjSparse Sparse
  | AdjVal SubExp
  | AdjZero Shape PrimType
  deriving (Eq, Ord, Show)

instance Substitute Adj where
  substituteNames m (AdjVal (Var v)) = AdjVal $ Var $ substituteNames m v
  substituteNames _ adj = adj

-- | Create an array of the given shape and element type consisting of zeroes.
-- The shape may be empty, meaning this function can (despite its name) also
-- create non-arrays.
zeroArray :: (MonadBuilder m) => Shape -> Type -> m VName
zeroArray shape t
  | shapeRank shape == 0 =
      letExp "zero" $ zeroExp t
  | otherwise = do
      zero <- letSubExp "zero" $ zeroExp t
      attributing (oneAttr "sequential") $
        letExp "zeroes_" . BasicOp $
          Replicate shape zero

sparseArray :: Sparse -> ADM VName
sparseArray (Sparse shape t vec_dims ivs) = do
  flip (foldM f) ivs =<< zeroArray shape (Prim t)
  where
    f arr (check, i, se) = addAdjIndex check vec_dims arr i se

-- | @addAdjSlice vec_rank adj slice d@ adds @d@ to the part of the
-- adjoint @adj@ that corresponds to @slice@ of the primal value.  The
-- adjoint is an accumulator or an array, and has @vec_rank@ vector
-- dimensions outermost, which @slice@ does not mention.  An empty
-- slice denotes the whole value.  The slice must be in bounds.
addAdjSlice :: Int -> VName -> Slice SubExp -> VName -> ADM VName
addAdjSlice vec_rank adj slice d = do
  adj_t <- lookupType adj
  case adj_t of
    Acc {} -> updateAccSlice Unsafe vec_rank adj slice d
    _
      | null $ unSlice slice ->
          letExp (baseName adj) =<< addExp adj d
      | otherwise -> do
          let adj_slice = sliceAt adj_t vec_rank $ unSlice slice
          adj_v <- letExp (baseName adj <> "_slice") $ BasicOp $ Index adj adj_slice
          letInPlace (baseName adj) adj adj_slice =<< addExp adj_v d

-- | As 'addAdjSlice', for an accumulator adjoint, with the given
-- safety for the updates.
updateAccSlice :: Safety -> Int -> VName -> Slice SubExp -> VName -> ADM VName
updateAccSlice safety vec_rank acc slice d = do
  attrs <- asks envAttrs
  shape <- arrayShape <$> lookupType d
  let slice_rank = length $ sliceDims slice
  ~[acc'] <-
    attributing attrs $
      tabNest shape [d, acc] $ \is [d', acc'] -> do
        let (vec_is, val_is) = splitAt vec_rank is
            (slice_is, elem_is) = splitAt slice_rank val_is
        slice_is' <-
          traverse (toSubExp "index") $
            fixSlice (fmap pe64 slice) (map le64 slice_is)
        letTupExp (baseName acc') . BasicOp $
          UpdateAcc safety acc' (map Var vec_is ++ slice_is' ++ map Var elem_is) [Var d']
  pure acc'

-- | @addAdjIndex check vec_rank adj i v@ adds @v@ to the adjoint
-- @adj@ at index @i@ of the primal value, if @check@ permits.
addAdjIndex :: InBounds -> Int -> VName -> SubExp -> SubExp -> ADM VName
addAdjIndex check vec_rank adj i v = do
  adj_t <- lookupType adj
  v' <- letExp "v" $ BasicOp $ SubExp v
  let slice = Slice [DimFix i]
  case (check, adj_t) of
    (AssumeBounds, _) -> addAdjSlice vec_rank adj slice v'
    (OutOfBounds, _) -> pure adj
    (CheckBounds _, Acc {}) -> updateAccSlice Safe vec_rank adj slice v'
    -- Adding to an array element reads it, so the whole update must be
    -- guarded.
    (CheckBounds b, _) ->
      letExp (baseName adj)
        =<< eIf
          (maybe (eDimInBounds (eSubExp (arraySize vec_rank adj_t)) (eSubExp i)) eSubExp b)
          (buildBody_ $ varsRes . pure <$> addAdjSlice vec_rank adj slice v')
          (resultBodyM [Var adj])

adjFromVar :: VName -> Adj
adjFromVar = AdjVal . Var

adjFromParam :: Param t -> Adj
adjFromParam = adjFromVar . paramName

unitAdjOfType :: Type -> ADM Adj
unitAdjOfType t = AdjVal <$> letSubExp "adj_unit" (oneExp t)

-- | The values representing an adjoint in symbolic form. This is used for when
-- we wish to return an Adj from a Body or similar without forcing
-- manifestation. Also returns a function for reassembling the Adj from a new
-- representation (the list must have the same length). The reassembled Adj
-- refers only to the new representation, so the bounds of a sparse entry are
-- checked dynamically, except for entries with 'AssumeBounds', which must then
-- be in bounds in every body the representation may come from.
adjRep :: Adj -> ([SubExp], [SubExp] -> Adj)
adjRep (AdjVal se) = ([se], \[se'] -> AdjVal se')
adjRep (AdjZero shape pt) = ([], \[] -> AdjZero shape pt)
adjRep (AdjSparse (Sparse shape pt vd ivs)) =
  (concatMap ivRep ivs, AdjSparse . Sparse shape pt vd . repIvs ivs)
  where
    ivRep (_, i, v) = [i, v]
    repIvs ((check, _, _) : ivs') (i : v : ses) =
      (check', i, v) : repIvs ivs' ses
      where
        check' = case check of
          AssumeBounds -> AssumeBounds
          _ -> CheckBounds Nothing
    repIvs _ _ = []

-- | Conveniently convert a list of Adjs to their representation, as
-- well as produce a function for converting back.
adjsReps :: [Adj] -> ([SubExp], [SubExp] -> [Adj])
adjsReps adjs =
  let (reps, fs) = unzip $ map adjRep adjs
   in (concat reps, zipWith ($) fs . chunks (map length reps))

data RState = RState
  { stateAdjs :: M.Map VName Adj,
    stateLoopTape :: Substitutions,
    stateSubsts :: Substitutions,
    stateNameSource :: VNameSource
  }

data REnv = REnv
  { envAdjShape :: Shape,
    envAttrs :: Attrs,
    -- | The certificates of those accumulators that have a combining operator,
    -- and so do not behave like overwrites.  See Note [Adjoints of
    -- accumulators].
    envOperatorAccs :: Names
  }

newtype ADM a = ADM (BuilderT SOACS (ReaderT REnv (State RState)) a)
  deriving
    ( Functor,
      Applicative,
      Monad,
      MonadState RState,
      MonadReader REnv,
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
askShape = ADM $ lift $ asks envAdjShape

runADM :: (MonadFreshNames m) => Shape -> Attrs -> ADM a -> m a
runADM shape attrs (ADM m) =
  modifyNameSource $ \vn ->
    second stateNameSource $
      runState
        ( runReaderT (fst <$> runBuilderT m mempty) $
            REnv shape attrs mempty
        )
        (RState mempty mempty mempty vn)

adjVal :: Adj -> ADM VName
adjVal (AdjVal se) = letExp "const_val_adj" $ BasicOp $ SubExp se
adjVal (AdjSparse sparse) = sparseArray sparse
adjVal (AdjZero shape t) = zeroArray shape $ Prim t

-- | Set a specific adjoint.
setAdj :: VName -> Adj -> ADM ()
setAdj v v_adj = modify $ \env ->
  env {stateAdjs = M.insert v v_adj $ stateAdjs env}

-- | Set an 'AdjVal' adjoint.  Simple wrapper around 'setAdj'.
insAdj :: VName -> VName -> ADM ()
insAdj v = setAdj v . AdjVal . Var

adjVName :: VName -> ADM VName
adjVName v = newVName (baseName v <> "_adj")

-- | Copy the variable if it is an array.
copyIfArray :: VName -> ADM VName
copyIfArray v = do
  v_t <- lookupType v
  case v_t of
    Array {} ->
      letExp (baseName v <> "_copy") . BasicOp $ Replicate mempty (Var v)
    _ -> pure v

-- | Create copies of all arrays consumed in the given statement, and
-- return statements which include copies of the consumed arrays.
--
-- See Note [Consumption].
copyConsumedArrsInStm :: Stm SOACS -> ADM (Substitutions, Stms SOACS)
copyConsumedArrsInStm s = inScopeOf s $ collectStms $ copyConsumedArrsInStm' s
  where
    copyConsumedArrsInStm' stm =
      let onConsumed v = inScopeOf s $ do
            v_t <- lookupType v
            case v_t of
              Array {} -> do
                v' <-
                  letExp (baseName v <> "_ad_copy") . BasicOp $
                    Replicate mempty (Var v)
                addSubstitution v' v
                pure [(v, v')]
              _ -> pure mempty

          consumed =
            namesToList . consumedInStms $
              fst (Alias.analyseStms mempty (oneStm stm))
       in M.fromList . mconcat <$> mapM onConsumed consumed

copyConsumedArrsInBody :: [VName] -> Body SOACS -> ADM Substitutions
copyConsumedArrsInBody dontCopy b =
  mconcat <$> mapM onConsumed (filter (`notElem` dontCopy) $ namesToList $ consumedInBody (Alias.analyseBody mempty b))
  where
    onConsumed v = do
      v_t <- lookupType v
      case v_t of
        Acc {} -> error $ "copyConsumedArrsInBody: Acc " <> prettyString v
        Array {} ->
          M.singleton v
            <$> letExp
              (baseName v <> "_ad_copy")
              (BasicOp $ Replicate mempty (Var v))
        _ -> pure mempty

returnSweepCode :: ADM a -> ADM a
returnSweepCode m = do
  (a, stms) <- collectStms m
  substs <- gets stateSubsts
  addStms $ substituteNames substs stms
  pure a

addSubstitution :: VName -> VName -> ADM ()
addSubstitution v v' = modify $ \env ->
  env {stateSubsts = M.insert v v' $ stateSubsts env}

-- While evaluating this action, pretend these variables have no
-- adjoints.  Restore current adjoints afterwards.  This is used for
-- handling certain nested operations. XXX: feels like this should
-- really be part of subAD, somehow.  Main challenge is that we don't
-- want to blank out Accumulator adjoints.  Also, might be inefficient
-- to blank out array adjoints.
noAdjsFor :: Names -> ADM a -> ADM a
noAdjsFor names m = do
  old <- gets $ \env -> mapMaybe (`M.lookup` stateAdjs env) names'
  modify $ \env -> env {stateAdjs = foldl' (flip M.delete) (stateAdjs env) names'}
  x <- m
  modify $ \env -> env {stateAdjs = M.fromList (zip names' old) <> stateAdjs env}
  pure x
  where
    names' = namesToList names

-- | @tabNest shape vs f@ constructs a map nest over @shape@, which also maps
-- over the outer dimensions of the arrays @vs@.  Accumulators in @vs@ are
-- passed through.  In the innermost body, @f@ is called with the indices and
-- the elements of @vs@.
tabNest ::
  (MonadBuilder m, Rep m ~ SOACS) =>
  Shape ->
  [VName] ->
  ([VName] -> [VName] -> m [VName]) ->
  m [VName]
tabNest = tabNest' [] . shapeDims
  where
    tabNest' is [] vs f = f (reverse is) vs
    tabNest' is (w : ws) vs f = do
      iota <-
        letExp "tab_iota" . BasicOp $
          Iota w (intConst Int64 0) (intConst Int64 1) Int64
      iparam <- newParam "i" $ Prim int64
      params <- forM vs $ \v ->
        newParam (baseName v <> "_p") . rowType =<< lookupType v
      ((ret, res), stms) <- collectStms . localScope (scopeOfLParams (iparam : params)) $ do
        res <- tabNest' (paramName iparam : is) ws (map paramName params) f
        ret <- mapM lookupType res
        pure (ret, varsRes res)
      let lam = Lambda (iparam : params) ret (Body () stms res)
      letTupExp "tab" . Op . Screma w (iota : vs) =<< mapSOAC lam

-- | Construct a lambda for binop'ing two values of the given type,
-- which may be arrays.
vecOpLambda :: (PrimType -> BinOp) -> Type -> ADM (Lambda SOACS)
vecOpLambda bop (Prim pt) = binOpLambda (bop pt) pt
vecOpLambda bop t@Array {} = do
  xs_p <- newParam "xs" t
  ys_p <- newParam "ys" t
  lam <- vecOpLambda bop $ rowType t
  body <- insertStmsM $ do
    res <-
      letSubExp "lam_map"
        . Op
        . Screma (arraySize 0 t) [paramName xs_p, paramName ys_p]
        =<< mapSOAC lam
    pure $ resultBody [res]
  pure
    Lambda
      { lambdaParams = [xs_p, ys_p],
        lambdaReturnType = [t],
        lambdaBody = body
      }
vecOpLambda _ t =
  error $ "vecOpLambda: " ++ show t

-- | Construct an expression for adding the two variables.
addExp :: VName -> VName -> ADM (Exp SOACS)
addExp x y = do
  x_t <- lookupType x
  case x_t of
    Prim pt ->
      pure $ BasicOp $ BinOp (addBinOp pt) (Var x) (Var y)
    Array {} -> do
      lam <- addLambda $ rowType x_t
      Op . Screma (arraySize 0 x_t) [x, y] <$> mapSOAC lam
    _ ->
      error $ "addExp: unexpected type: " ++ prettyString x_t

-- | Construct an expression for performing this binary operation on two variables.
vecOpExp :: (PrimType -> BinOp) -> VName -> VName -> ADM (Exp SOACS)
vecOpExp bop x y = do
  x_t <- lookupType x
  case x_t of
    Prim pt ->
      pure $ BasicOp $ BinOp (bop pt) (Var x) (Var y)
    Array {} -> do
      lam <- vecOpLambda bop $ rowType x_t
      Op . Screma (arraySize 0 x_t) [x, y] <$> mapSOAC lam
    _ ->
      error $ "vecOpExp: unexpected type: " ++ prettyString x_t

lookupAdj :: VName -> ADM Adj
lookupAdj v = do
  maybeAdj <- gets $ M.lookup v . stateAdjs
  adj_shape <- askShape
  case maybeAdj of
    Nothing -> do
      v_t <- lookupType v
      case v_t of
        Acc _ shape [Prim t] -> pure $ AdjZero shape t
        Acc _ shape [t] -> pure $ AdjZero (shape <> arrayShape t) (elemType t)
        Acc {} -> error $ "lookupAdj: Non-singleton accumulator adjoint: " <> prettyString v_t
        _ -> pure $ AdjZero (adj_shape <> arrayShape v_t) (elemType v_t)
    Just v_adj -> pure v_adj

lookupAdjVal :: VName -> ADM VName
lookupAdjVal v = adjVal =<< lookupAdj v

-- | Run the action with the adjoint of the variable, unless the adjoint is
-- statically known to be zero. A zero adjoint contributes nothing. This is not
-- just an optimisation; it also helps avoid multiplying a zero adjoint with an
-- infinity (which would produce NaN). The issue is that a zero adjoint is
-- really more like a "null" value, but that is not how it is treated by IEEE
-- arithmetic.
withNonzeroAdj :: VName -> (VName -> ADM ()) -> ADM ()
withNonzeroAdj v f = do
  v_adj <- lookupAdj v
  case v_adj of
    AdjZero {} -> pure ()
    _ -> f =<< adjVal v_adj

updateAdjIndex :: VName -> (InBounds, SubExp) -> SubExp -> ADM ()
updateAdjIndex v (check, i) se = do
  maybeAdj <- gets $ M.lookup v . stateAdjs
  t <- lookupType v
  adj_shape <- askShape
  let iv = (check, i, se)
      vec_dims = shapeRank adj_shape
      full_shape = adj_shape <> arrayShape t
  case maybeAdj of
    Nothing ->
      setAdj v $ AdjSparse $ Sparse full_shape (elemType t) vec_dims [iv]
    Just (AdjZero {}) ->
      setAdj v $ AdjSparse $ Sparse full_shape (elemType t) vec_dims [iv]
    Just (AdjSparse (Sparse shape pt vd ivs)) ->
      setAdj v $ AdjSparse $ Sparse shape pt vd $ iv : ivs
    Just adj@AdjVal {} -> do
      v_adj <- adjVal adj
      insAdj v =<< addAdjIndex check vec_dims v_adj i se

-- | @updateAdjIndices v shape f@ adds to the adjoint of @v@ at many indices.
-- For each index @is@ of @shape@, @f is@ returns an index of @v@ and the value
-- to add there.  Values added at the same index are summed, and out-of-bounds
-- indices are ignored.
--
-- Potential future improvement: if we know that the indices a distinct (very
-- common) and @v@ does not have any adjoint (meaning implicitly all-zero), then
-- we could do this with a @scatter@-like 'WithAcc' with no operator, and thus
-- saving a read before the write. I think this case is reasonably common.
updateAdjIndices :: VName -> Shape -> ([VName] -> Builder SOACS ([SubExp], VName)) -> ADM ()
updateAdjIndices v shape f = do
  v_adj <- lookupAdjVal v
  v_adj_t <- lookupType v_adj
  case v_adj_t of
    Acc {} -> insAdj v =<< update v_adj
    _ -> do
      input <- withAccInput v_adj
      ~[v_adj'] <- withAcc [input] $ \ ~[acc] -> varsRes . pure <$> update acc
      insAdj v v_adj'
  where
    update acc = do
      vec_rank <- shapeRank <$> askShape
      ~[acc'] <- tabNest shape [acc] $ \is ~[acc_p] -> do
        ((i, x), stms) <- runBuilder $ f is
        addStms stms
        pure <$> updateAccSlice Safe vec_rank acc_p (Slice $ map DimFix i) x
      pure acc'

-- | Construct a 'WithAcc' with the given inputs, whose body is produced by the
-- action from the accumulators.
withAcc ::
  [(Shape, [VName], Maybe (Lambda SOACS, [SubExp]))] ->
  ([VName] -> ADM Result) ->
  ADM [VName]
withAcc [] m =
  mapM (letExp "withacc_res" . BasicOp . SubExp . resSubExp) =<< m []
withAcc inputs m = do
  (cert_params, acc_params) <- fmap unzip $
    forM inputs $ \(shape, arrs, _) -> do
      cert_param <- newParam "acc_cert_p" $ Prim Unit
      ts <- mapM (fmap (stripArray (shapeRank shape)) . lookupType) arrs
      acc_param <- newParam "acc_p" $ Acc (paramName cert_param) shape ts
      pure (cert_param, acc_param)
  acc_lam <-
    subAD $ mkLambda (cert_params ++ acc_params) $ m $ map paramName acc_params
  letTupExp "withhacc_res" $ WithAcc inputs acc_lam

-- | A 'WithAcc' input whose updates are added to the given adjoint array.
withAccInput :: VName -> ADM (Shape, [VName], Maybe (Lambda SOACS, [SubExp]))
withAccInput v_adj = do
  v_adj_t <- lookupType v_adj
  let shape = arrayShape v_adj_t
      pt = elemType v_adj_t
  add_lam <- accAddLambda (shapeRank shape) [Prim pt]
  zero <- letSubExp "zero" $ zeroExp $ Prim pt
  pure (shape, [v_adj], Just (add_lam, [zero]))

updateAdj :: VName -> VName -> ADM ()
updateAdj = updateAdjSlice (Slice [])

updateAdjSlice :: Slice SubExp -> VName -> VName -> ADM ()
updateAdjSlice (Slice [DimFix i]) v d =
  updateAdjIndex v (AssumeBounds, i) (Var d)
updateAdjSlice slice v d = do
  maybeAdj <- gets $ M.lookup v . stateAdjs
  case (maybeAdj, unSlice slice) of
    (Nothing, []) -> insAdj v d
    _ -> do
      v_adj <- lookupAdjVal v
      vec_rank <- shapeRank <$> askShape
      insAdj v =<< addAdjSlice vec_rank v_adj slice d

updateSubExpAdj :: SubExp -> VName -> ADM ()
updateSubExpAdj Constant {} _ = pure ()
updateSubExpAdj (Var v) d = void $ updateAdj v d

-- | Is this primal variable active in the AD sense?  FIXME: this is
-- (obviously) much too conservative.
isActive :: VName -> ADM Bool
isActive = fmap (/= Prim Unit) . lookupType

-- | Ignore any changes to adjoints made while evaluating this action.
subAD :: ADM a -> ADM a
subAD m = do
  old_state_adjs <- gets stateAdjs
  x <- m
  modify $ \s -> s {stateAdjs = old_state_adjs}
  pure x

subSubsts :: ADM a -> ADM a
subSubsts m = do
  old_state_substs <- gets stateSubsts
  x <- m
  modify $ \s -> s {stateSubsts = old_state_substs}
  pure x

data VjpOps = VjpOps
  { vjpLambda :: [Adj] -> [VName] -> Lambda SOACS -> ADM (Lambda SOACS),
    vjpStm :: Stm SOACS -> ADM () -> ADM (),
    vjpBody :: [Adj] -> [VName] -> Body SOACS -> ADM (Body SOACS)
  }

-- | @setLoopTape v vs@ establishes @vs@ as the name of the array
-- where values of loop parameter @v@ from the forward pass are
-- stored.
setLoopTape :: VName -> VName -> ADM ()
setLoopTape v vs = modify $ \env ->
  env {stateLoopTape = M.insert v vs $ stateLoopTape env}

-- | Look-up the name of the array where @v@ is stored.
lookupLoopTape :: VName -> ADM (Maybe VName)
lookupLoopTape v = gets $ M.lookup v . stateLoopTape

-- | @substLoopTape v v'@ substitutes the key @v@ for @v'@. That is,
-- if @v |-> vs@ then after the substitution @v' |-> vs@ (and @v@
-- points to nothing).
substLoopTape :: VName -> VName -> ADM ()
substLoopTape v v' = mapM_ (setLoopTape v') =<< lookupLoopTape v

-- | Renames the keys of the loop tape. Useful for fixing the
-- the names in the loop tape after a loop rename.
renameLoopTape :: Substitutions -> ADM ()
renameLoopTape = mapM_ (uncurry substLoopTape) . M.toList

-- | Disable vector AD within the provided action. This results in a map that
-- computes each adjoint explicitly, then assembles the resulting adjoint
-- vectors. This is useful for constructs (such as scans) where vector AD is
-- impractical or inefficient.
locallyNonvector ::
  (FreeIn e) =>
  -- | Something that represents all the free variables used in the action.
  -- Usually just an expression or statement.
  e ->
  ADM () ->
  ADM ()
locallyNonvector e m = do
  adj_shape <- askShape
  if adj_shape == mempty
    then m
    else do
      -- We map over all adjoints of free variables in 'e'. To avoid clutter, we
      -- only consider those that actually have known nonzero adjoints. We
      -- cannot index/slice accumulators, so each adjoint that is an accumulator
      -- is instead hidden inside the map, and what the map computes for it is
      -- added to it afterwards. An alternative solution would be to allow a
      -- kind of "sub-accumulator", where a leading index (in this case a vector
      -- index) is added to every update. This would be a less local change, so
      -- it has not been done for now, although it means we construct full dense
      -- adjoints for these. We may want to revisit this in the future.
      e_adjs <- filterM knownAdjoint e_free
      acc_adjs <- filterM accAdjoint e_adjs
      let arr_adjs = filter (`notElem` acc_adjs) e_adjs
      arr_adjs_vals <- mapM lookupAdjVal arr_adjs
      e_free_adjs <- mkMap "nonvec_adj" adj_shape arr_adjs_vals $ \arr_adjs_vals' -> do
        zipWithM_ insAdj arr_adjs arr_adjs_vals'
        noAdjsFor (namesFromList acc_adjs)
          . local (\env -> env {envAdjShape = mempty})
          $ m >> mapM lookupAdjVal e_free
      forM_ (zip e_free e_free_adjs) $ \(v, v_adj) ->
        if v `elem` acc_adjs then updateAdj v v_adj else insAdj v v_adj
  where
    e_free = namesToList $ freeIn e

    knownAdjoint v = do
      v_adj <- lookupAdj v
      pure $ case v_adj of
        AdjZero {} -> False
        _ -> True

    accAdjoint v = isAcc <$> (lookupType =<< lookupAdjVal v)

-- | Note that these accumulator certificates belong to accumulators that have
-- a combining operator, for the duration of the action.
withOperatorAccs :: [VName] -> ADM a -> ADM a
withOperatorAccs certs = local $ \env ->
  env {envOperatorAccs = namesFromList certs <> envOperatorAccs env}

-- | Does this accumulator certificate belong to an accumulator with a
-- combining operator, rather than a scatter-like one that overwrites?  See Note
-- [Adjoints of accumulators].
isOperatorAcc :: VName -> ADM Bool
isOperatorAcc cert = ADM $ lift $ asks $ (cert `nameIn`) . envOperatorAccs

-- | @vecSlice t is@ indexes an adjoint of type @t@ with @is@, which is written
-- against the type of the corresponding primal value.  As the vector
-- dimensions are outermost in the adjoint, they must be skipped past.
vecSlice :: Type -> [DimIndex SubExp] -> ADM (Slice SubExp)
vecSlice t is = do
  adj_shape <- askShape
  pure $ sliceAt t (shapeRank adj_shape) is

-- | If we are doing vector AD, apply 'vecPerm' to the array.
vecToInner :: VName -> ADM VName
vecToInner v = do
  adj_shape <- askShape
  if adj_shape == mempty
    then pure v
    else do
      v_t <- lookupType v
      letExp (baseName v <> "_tr") . BasicOp . Rearrange v $
        vecPerm adj_shape v_t

-- Note [Consumption]
--
-- Parts of this transformation depends on duplicating computation.
-- This is a problem when a primal expression consumes arrays (via
-- e.g. Update).  For example, consider how we handle this conditional:
--
--   if b then ys with [0] = 0 else ys
--
-- This consumes the array 'ys', which means that when we later
-- generate code for the return sweep, we can no longer use 'ys'.
-- This is a problem, because when we call 'diffBody' on the branch
-- bodies, we'll keep the primal code (maybe it'll be removed by
-- simplification later - we cannot know).  A similar issue occurs for
-- SOACs.  Our solution is to make copies of all consumes arrays:
--
--  let ys_copy = copy ys
--
-- Then we generate code for the return sweep as normal, but replace _every
-- instance_ of 'ys' in the generated code with 'ys_copy'. This works because
-- Futhark does not have *semantic* in-place updates - any consumption violation
-- can be replaced with copies (on arrays, anyway).
--
-- If we are lucky, the uses of 'ys_copy' will be removed by
-- simplification, and there will be no overhead.  But even if not,
-- this is still (asymptotically) efficient because the array that is
-- being consumed must in any case have been produced within the code
-- that we are differentiating, so a copy is at most a scalar
-- overhead.  This is _not_ the case when loops are involved.
--
-- Also, the above only works for arrays, not accumulator variables.
-- Those will need some other mechanism.
