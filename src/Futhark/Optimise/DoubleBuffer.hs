{-# LANGUAGE TypeFamilies #-}

-- | Double buffering of memory in sequential loops inside parallel constructs.
--
-- Memory allocated inside a GPU kernel cannot be allocated dynamically, so
-- later passes (memory block merging and memory expansion) give each allocation
-- site a single block that is reused every time the site is executed. Those
-- passes are quite native, and cannot handle memory that is carried as a loop
-- dependency. Part of the purpose of this pass is to get rid of such
-- dependencies. To this end, this pass provides two strategies for double
-- buffering.
--
-- The first strategy is pointer switching. It takes loops of this form:
--
-- @
-- loop {..., A_mem, ..., A, ...} ... do {
--   ...
--   let A_out_mem = alloc(...) -- stores A_out
--   in {..., A_out_mem, ..., A_out, ...}
-- }
-- @
--
-- and turns them into
--
-- @
-- let A_in_mem = alloc(...)
-- let A_out_mem = alloc(...)
-- let A_in = copy A -- in A_in_mem
-- loop {..., A_mem=A_in_mem, A_out_mem, ..., A=A_in, ...} ... do {
--   ...
--   in {..., A_out_mem, A_mem, ..., A_out, ...}
-- }
-- @
--
-- The two blocks swap roles in every iteration. This requires that the
-- allocation of @A_out_mem@ is in the body and has a loop-invariant size. It
-- also requires that no loop result is stored in @A_mem@, because that block is
-- overwritten in the next iteration. This is not the case for a loop that
-- rotates its parameters, such as @(A, B) = (B, A')@.
--
-- Pointer switching is used for both GPU and multicore. On GPU, any loop that
-- still carries memory bound in its body into the next iteration is then made to
-- fit the pattern above by copying. This turns
--
-- @
-- loop {..., A_mem, ..., A, ...} ... do {
--   ...
--   -- A_out is in A_out_mem, which is bound in the body
--   in {..., A_out_mem, ..., A_out, ...}
-- }
-- @
--
-- into
--
-- @
-- loop {..., A_mem, ..., A, ...} ... do {
--   ...
--   let A_copy_mem = alloc(...)
--   let A_copy = copy A_out -- in A_copy_mem
--   in {..., A_copy_mem, ..., A_copy, ...}
-- }
-- @
--
-- where the size of @A_copy_mem@ is computed before the loop, after which we
-- apply pointer switching again. An array whose memory in the next iteration is
-- that of another array (as in a rotation) is also copied, so no result is
-- stored in the memory of a parameter. The copy uses a row-major index
-- function, so the array must have a loop-invariant shape, and we change the
-- results of the parameters used in its index function. This costs a copy per
-- iteration (besides the initial copy made by pointer switching), but it works
-- for any loop that meets those conditions.
module Futhark.Optimise.DoubleBuffer (doubleBufferGPU, doubleBufferMC) where

import Control.Monad
import Control.Monad.Reader
import Control.Monad.State
import Data.Bifunctor
import Data.List qualified as L
import Data.Map.Strict qualified as M
import Data.Maybe
import Futhark.Construct
import Futhark.IR.GPUMem as GPU
import Futhark.IR.MCMem as MC
import Futhark.IR.Mem.LMAD qualified as LMAD
import Futhark.Pass
import Futhark.Pass.ExplicitAllocations.GPU ()
import Futhark.Transform.Substitute
import Futhark.Util (mapAccumLM, nubOrd)

type OptimiseLoop rep =
  Pat (LetDec rep) ->
  [(FParam rep, SubExp)] ->
  Body rep ->
  Builder
    rep
    ( Pat (LetDec rep),
      [(FParam rep, SubExp)],
      Body rep
    )

type OptimiseOp rep =
  Op rep -> DoubleBufferM rep (Op rep)

data Env rep = Env
  { envScope :: Scope rep,
    envOptimiseLoop :: OptimiseLoop rep,
    envOptimiseOp :: OptimiseOp rep
  }

newtype DoubleBufferM rep a = DoubleBufferM
  { runDoubleBufferM :: ReaderT (Env rep) (State VNameSource) a
  }
  deriving (Functor, Applicative, Monad, MonadReader (Env rep), MonadFreshNames)

instance (ASTRep rep) => HasScope rep (DoubleBufferM rep) where
  askScope = asks envScope

instance (ASTRep rep) => LocalScope rep (DoubleBufferM rep) where
  localScope scope = local $ \env -> env {envScope = envScope env <> scope}

optimiseBody :: (ASTRep rep) => Body rep -> DoubleBufferM rep (Body rep)
optimiseBody body = do
  stms' <- optimiseStms $ stmsToList $ bodyStms body
  pure $ body {bodyStms = stms'}

optimiseStms :: (ASTRep rep) => [Stm rep] -> DoubleBufferM rep (Stms rep)
optimiseStms [] = pure mempty
optimiseStms (e : es) = do
  e_es <- optimiseStm e
  es' <- localScope (castScope $ scopeOf e_es) $ optimiseStms es
  pure $ e_es <> es'

optimiseStm :: forall rep. (ASTRep rep) => Stm rep -> DoubleBufferM rep (Stms rep)
optimiseStm (Let pat aux (Loop merge form body)) = do
  body' <-
    localScope (scopeOfLoopForm form <> scopeOfFParams (map fst merge)) $
      optimiseBody body
  opt_loop <- asks envOptimiseLoop
  ((pat', merge', body''), stms) <- runBuilder $ opt_loop pat merge body'
  pure $ stms <> oneStm (Let pat' aux $ Loop merge' form body'')
optimiseStm (Let pat aux e) = do
  onOp <- asks envOptimiseOp
  oneStm . Let pat aux <$> mapExpM (optimise onOp) e
  where
    optimise onOp =
      (identityMapper @rep)
        { mapOnBody = \_ x ->
            optimiseBody x :: DoubleBufferM rep (Body rep),
          mapOnOp = onOp
        }

optLoops :: OptimiseLoop rep -> DoubleBufferM rep m -> DoubleBufferM rep m
optLoops opt_loop = local $ \env -> env {envOptimiseLoop = opt_loop}

optimiseKernelBody ::
  (ASTRep rep) =>
  KernelBody rep ->
  DoubleBufferM rep (KernelBody rep)
optimiseKernelBody kbody = do
  stms' <- optimiseStms $ stmsToList $ bodyStms kbody
  pure $ kbody {bodyStms = stms'}

optimiseLambda ::
  (ASTRep rep) =>
  Lambda rep ->
  DoubleBufferM rep (Lambda rep)
optimiseLambda lam = do
  body <- localScope (castScope $ scopeOf lam) $ optimiseBody $ lambdaBody lam
  pure lam {lambdaBody = body}

type Constraints rep inner =
  ( Mem rep inner,
    BuilderOps rep,
    ExpDec rep ~ (),
    BodyDec rep ~ (),
    LetDec rep ~ LetDecMem
  )

extractAllocOf :: (Constraints rep inner) => Names -> VName -> Stms rep -> Maybe (Stm rep, Stms rep)
extractAllocOf bound needle stms = do
  (stm, stms') <- stmsHead stms
  case stm of
    Let (Pat [pe]) _ (Op (Alloc size _))
      | patElemName pe == needle,
        invariant size ->
          Just (stm, stms')
    _ ->
      let bound' = namesFromList (patNames (stmPat stm)) <> bound
       in second (oneStm stm <>) <$> extractAllocOf bound' needle stms'
  where
    invariant Constant {} = True
    invariant (Var v) = v `notNameIn` bound

isArrayIn :: VName -> Param FParamMem -> Bool
isArrayIn x (Param _ _ (MemArray _ _ _ (ArrayIn y _))) = x == y
isArrayIn _ _ = False

doubleBufferSpace :: Space -> Bool
doubleBufferSpace ScalarSpace {} = False
doubleBufferSpace _ = True

optimiseLoopBySwitching :: (Constraints rep inner) => OptimiseLoop rep
optimiseLoopBySwitching (Pat pes) merge body@(Body _ body_stms body_res) = do
  ((param_changes, body_stms'), (pes', merge', body_res')) <-
    second unzip3 <$> mapAccumLM check (id, body_stms) (zip3 pes merge body_res)
  pure
    ( Pat $ mconcat pes',
      map param_changes $ mconcat merge',
      Body () body_stms' $ mconcat body_res'
    )
  where
    bound_in_loop =
      namesFromList (map (paramName . fst) merge) <> boundInBody body

    findLmadOfArray v = listToMaybe . mapMaybe onStm $ stmsToList body_stms
      where
        onStm = listToMaybe . mapMaybe onPatElem . patElems . stmPat
        onPatElem (PatElem pe_v (MemArray _ _ _ (ArrayIn _ lmad)))
          | v == pe_v,
            not $ bound_in_loop `namesIntersect` freeIn lmad =
              Just lmad
        onPatElem _ = Nothing

    -- Double buffering reuses the memory of the parameter as the output memory
    -- of the next iteration, so that memory must not be carried into the next
    -- iteration by any loop result. A result is in that memory if it is the
    -- parameter itself, and may be if it is an existential memory block bound
    -- in the body. FIXME: this should probably be alias-aware.
    mem_bound_in_body =
      namesFromList
        [ patElemName pe'
        | stm <- stmsToList body_stms,
          not $ isAlloc $ stmExp stm,
          pe' <- patElems $ stmPat stm,
          MemMem {} <- [patElemDec pe']
        ]
    isAlloc (Op Alloc {}) = True
    isAlloc _ = False
    mayBeIn mem (Var v) = v == mem || v `nameIn` mem_bound_in_body
    mayBeIn _ Constant {} = False

    changeParam p_needle new (p, p_initial) =
      if p == p_needle then new else (p, p_initial)

    check (param_changes, body_stms') (pe, (param, arg), res)
      | Mem space <- paramType param,
        doubleBufferSpace space,
        Var arg_v <- arg,
        -- XXX: what happens if there are multiple arrays in the same
        -- memory block?
        [((arr_param, Var arr_param_initial), Var arr_v)] <-
          filter
            (isArrayIn (paramName param) . fst . fst)
            (zip merge $ map resSubExp body_res),
        MemArray pt shape _ (ArrayIn _ param_lmad) <- paramDec arr_param,
        Var arr_mem_out <- resSubExp res,
        not $ any (mayBeIn (paramName param) . resSubExp) body_res,
        Just arr_lmad <- findLmadOfArray arr_v,
        Just (arr_mem_out_alloc, body_stms'') <-
          extractAllocOf bound_in_loop arr_mem_out body_stms' = do
          -- Put the allocations outside the loop.
          num_bytes <-
            letSubExp "num_bytes" =<< toExp (primByteSize pt * (1 + LMAD.range arr_lmad))
          arr_mem_in <-
            letExp (baseName arg_v <> "_in") $ Op $ Alloc num_bytes space
          addStm arr_mem_out_alloc

          -- Construct additional pattern element and parameter for
          -- the memory block that is not used afterwards.
          pe_unused <-
            PatElem
              <$> newVName (baseName (patElemName pe) <> "_unused")
              <*> pure (MemMem space)
          param_out <-
            newParam (baseName (paramName param) <> "_out") (MemMem space)

          -- Copy the initial array value to the input memory, with
          -- the same index function as the result.
          arr_v_copy <- newVName $ baseName arr_v <> "_db_copy"
          let arr_initial_info =
                MemArray pt shape NoMode $ ArrayIn arr_mem_in arr_lmad
              arr_initial_pe =
                PatElem arr_v_copy arr_initial_info
          addStm . Let (Pat [arr_initial_pe]) (defAux ()) . BasicOp $
            Replicate mempty (Var arr_param_initial)
          -- AS a trick we must make the array parameter Consume to
          -- avoid unfortunate hoisting (see #1533) because we are
          -- invalidating the underlying memory.
          let arr_param' =
                Param mempty (paramName arr_param) $
                  MemArray pt shape Consume (ArrayIn (paramName param) param_lmad)

          -- We must also update the initial values of the parameters
          -- used in the index function of this array parameter, such
          -- that they match the result.
          let mkUpdate lmad_v =
                case L.find ((== lmad_v) . paramName . fst . fst) $
                  zip merge body_res of
                  Nothing -> id
                  Just ((p, _), p_res) -> changeParam p (p, resSubExp p_res)
              updateLmadParam =
                foldl (.) id $ map mkUpdate $ namesToList $ freeIn param_lmad

          pure
            ( ( updateLmadParam
                  . changeParam arr_param (arr_param', Var arr_v_copy)
                  . param_changes,
                substituteNames (M.singleton arr_mem_out (paramName param_out)) body_stms''
              ),
              ( [pe, pe_unused],
                [(param, Var arr_mem_in), (param_out, Var arr_mem_out)],
                [ res {resSubExp = Var $ paramName param_out},
                  subExpRes $ Var $ paramName param
                ]
              )
            )
      | otherwise =
          pure
            ( (param_changes, body_stms'),
              ([pe], [(param, arg)], [res])
            )

-- | If the loop carries memory bound in its body into the next iteration,
-- replace the results of the arrays involved with copies in fresh allocations
-- of loop-invariant size, which makes the loop suitable for pointer switching.
copyLoopResults :: [(FParam GPUMem, SubExp)] -> Body GPUMem -> Builder GPUMem (Body GPUMem)
copyLoopResults merge body@(Body _ body_stms body_res)
  | any carriedFromBody merge_res,
    Just copies <- mapM copyResult $ filter needsCopy params = do
      (copy_stms, new_res) <- bimap mconcat mconcat . unzip <$> sequence copies
      let onRes p res =
            maybe res (\se -> res {resSubExp = se}) $
              lookup (paramName p) new_res
      pure $ Body () (body_stms <> copy_stms) $ zipWith onRes params body_res
  | otherwise = pure body
  where
    params = map fst merge
    param_names = namesFromList $ map paramName params
    bound_in_body = boundInBody body
    merge_res = zip params $ map resSubExp body_res
    resultOf v = snd <$> L.find ((== v) . paramName . fst) merge_res

    carriedFromBody (p, Var v)
      | MemMem space <- paramDec p =
          doubleBufferSpace space && v `nameIn` bound_in_body
    carriedFromBody _ = False

    memSpace mem = do
      MemMem space <- paramDec <$> L.find ((== mem) . paramName) params
      Just space

    -- An array must be copied if its memory in the next iteration may be
    -- allocated in the body, or may be the memory of another array.
    needsCopy p
      | MemArray _ _ _ (ArrayIn mem _) <- paramDec p,
        Just space <- memSpace mem,
        doubleBufferSpace space,
        Just (Var v) <- resultOf mem =
          v `nameIn` bound_in_body || (v /= mem && any (isArrayIn v) params)
      | otherwise = False

    ctxParam x
      | LeafExp v _ <- untyped x, v `nameIn` param_names = Just v
      | otherwise = Nothing

    -- Copying the result of an array parameter is possible if its shape is
    -- loop-invariant, it is the only array in its memory block, and its index
    -- function can be made row-major by changing the results of the loop
    -- parameters used in it. The sizes are computed before the loop, and the
    -- copy is made at the end of the body.
    copyResult p = do
      MemArray pt shape _ (ArrayIn mem lmad) <- Just $ paramDec p
      space <- memSpace mem
      guard $ not $ freeIn shape `namesIntersect` param_names
      guard $ map paramName (filter (isArrayIn mem) params) == [paramName p]
      let dims = map pe64 $ shapeDims shape
          lmad' = LMAD.iota 0 dims
          parts = zip (LMAD.existentialized lmad) (LMAD.existentialized lmad')
          ctx = [(v, y) | (x, y) <- parts, Just v <- [ctxParam x]]
          others = freeIn $ map paramDec $ filter ((/= paramName p) . paramName) params
      guard $ and [x == y | (x, y) <- parts, isNothing $ ctxParam x]
      guard $ nubOrd (map fst ctx) == map fst ctx
      guard $ not $ any ((`nameIn` others) . fst) ctx
      Just $ do
        num_bytes <- letSubExp "num_bytes" <=< toExp $ primByteSize pt * product dims
        ctx_res <- mapM (traverse (letSubExp "ctx" <=< toExp)) ctx
        mem_copy <- newVName $ baseName mem <> "_copy"
        arr_copy <- newVName $ baseName (paramName p) <> "_copy"
        let arr_res = fromMaybe (Var (paramName p)) $ resultOf $ paramName p
            copy_dec = MemArray pt shape NoMode $ ArrayIn mem_copy lmad'
            stms =
              stmsFromList
                [ Let (Pat [PatElem mem_copy $ MemMem space]) (defAux ()) . Op $
                    Alloc num_bytes space,
                  Let (Pat [PatElem arr_copy copy_dec]) (defAux ()) . BasicOp $
                    Replicate mempty arr_res
                ]
        pure (stms, (mem, Var mem_copy) : (paramName p, Var arr_copy) : ctx_res)

-- | On GPU, we copy the results that pointer switching cannot handle, after
-- which it can.
optimiseLoopGPU :: OptimiseLoop GPUMem
optimiseLoopGPU pat merge body = do
  (pat', merge', body') <- optimiseLoopBySwitching pat merge body
  body'' <- copyLoopResults merge' body'
  optimiseLoopBySwitching pat' merge' body''

-- | The double buffering pass definition.
doubleBuffer :: (Mem rep inner) => String -> String -> OptimiseOp rep -> Pass rep rep
doubleBuffer name desc onOp =
  Pass
    { passName = name,
      passDescription = desc,
      passFunction = intraproceduralTransformation optimise
    }
  where
    optimise scope stms = modifyNameSource $ \src ->
      let m =
            runDoubleBufferM $ localScope scope $ optimiseStms $ stmsToList stms
       in runState (runReaderT m env) src

    env = Env mempty doNotTouchLoop onOp
    doNotTouchLoop pat merge body = pure (pat, merge, body)

optimiseGPUOp :: OptimiseOp GPUMem
optimiseGPUOp (Inner (SegOp op)) =
  optLoops optimiseLoopGPU $ Inner . SegOp <$> mapSegOpM mapper op
  where
    mapper =
      identitySegOpMapper
        { mapOnSegBinOpLambda = optimiseLambda,
          mapOnSegPostOpLambda = optimiseLambda,
          mapOnSegOpBody = optimiseKernelBody
        }
optimiseGPUOp (Inner (GPUBody ts body)) =
  optLoops optimiseLoopGPU $ Inner . GPUBody ts <$> optimiseBody body
optimiseGPUOp op = pure op

optimiseMCOp :: OptimiseOp MCMem
optimiseMCOp (Inner (ParOp par_op op)) =
  optLoops optimiseLoopBySwitching $
    Inner
      <$> (ParOp <$> traverse (mapSegOpM mapper) par_op <*> mapSegOpM mapper op)
  where
    mapper =
      identitySegOpMapper
        { mapOnSegBinOpLambda = optimiseLambda,
          mapOnSegPostOpLambda = optimiseLambda,
          mapOnSegOpBody = optimiseKernelBody
        }
optimiseMCOp op = pure op

-- | The pass for GPU kernels.
doubleBufferGPU :: Pass GPUMem GPUMem
doubleBufferGPU =
  doubleBuffer
    "Double buffer GPU"
    "Double buffer memory in sequential loops (GPU rep)."
    optimiseGPUOp

-- | The pass for multicore
doubleBufferMC :: Pass MCMem MCMem
doubleBufferMC =
  doubleBuffer
    "Double buffer MC"
    "Double buffer memory in sequential loops (MC rep)."
    optimiseMCOp
