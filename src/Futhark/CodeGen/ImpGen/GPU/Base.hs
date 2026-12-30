{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}

module Futhark.CodeGen.ImpGen.GPU.Base
  ( KernelConstants (..),
    kernelGlobalThreadId,
    kernelLocalThreadId,
    kernelBlockId,
    threadOperations,
    keyWithEntryPoint,
    CallKernelGen,
    InKernelGen,
    Locks (..),
    HostEnv (..),
    Target (..),
    KernelEnv (..),
    blockReduce,
    warpLocal,
    blockScan,
    blockLoop,
    peeledKernelLoop,
    isActive,
    sKernel,
    sKernelThread,
    KernelAttrs (..),
    defKernelAttrs,
    lvlKernelAttrs,
    allocLocal,
    compileThreadResult,
    virtualiseBlocks,
    kernelLoop,
    blockCoverSpace,
    fenceForArrays,
    updateAcc,
    bookkeepingArray,
    zeroedCounters,
    isPrimParam,
    kernelConstToExp,
    getSize,
    isConstExp,

    -- * Host-level bulk operations
    sReplicate,
    sIota,

    -- * Atomics
    AtomicBinOp,
    atomicUpdateLocking,
    Locking (..),
    AtomicUpdate (..),
    DoAtomicUpdate,
    writeAtomic,
  )
where

import Control.Monad
import Data.List qualified as L
import Data.Map.Strict qualified as M
import Data.Maybe
import Futhark.CodeGen.ImpCode.GPU qualified as Imp
import Futhark.CodeGen.ImpGen
import Futhark.Error
import Futhark.IR.GPUMem
import Futhark.IR.Mem.LMAD qualified as LMAD
import Futhark.Transform.Rename
import Futhark.Util (dropLast, nubOrd, splitFromEnd, takeLast)
import Futhark.Util.IntegralExp (ceilDiv, quot, rem)
import Prelude hiding (quot, rem)

-- | Which target are we ultimately generating code for?  While most
-- of the kernels code is the same, there are some cases where we
-- generate special code based on the ultimate low-level API we are
-- targeting.
data Target = CUDA | OpenCL | HIP | Metal

-- | Information about the locks available for accumulators.
data Locks = Locks
  { locksArray :: VName,
    locksCount :: Int
  }

data HostEnv = HostEnv
  { hostAtomics :: AtomicBinOp,
    hostTarget :: Target,
    hostLocks :: M.Map VName Locks
  }

data KernelEnv = KernelEnv
  { kernelAtomics :: AtomicBinOp,
    kernelTarget :: Target,
    kernelConstants :: KernelConstants,
    kernelLocks :: M.Map VName Locks
  }

type CallKernelGen = ImpM GPUMem HostEnv Imp.HostOp

type InKernelGen = ImpM GPUMem KernelEnv Imp.KernelOp

data KernelConstants = KernelConstants
  { kernelGlobalThreadIdVar :: TV Int32,
    kernelLocalThreadIdVar :: TV Int32,
    kernelBlockIdVar :: TV Int32,
    kernelNumBlocksCount :: Count NumBlocks SubExp,
    kernelBlockSizeCount :: Count BlockSize SubExp,
    kernelNumBlocks :: Imp.TExp Int64,
    kernelBlockSize :: Imp.TExp Int64,
    kernelNumThreads :: Imp.TExp Int32,
    kernelWaveSize :: Imp.TExp Int32,
    -- | A mapping from dimensions of nested SegOps to already
    -- computed local thread IDs.  Only valid in non-virtualised case.
    kernelLocalIdMap :: M.Map [SubExp] [Imp.TExp Int32],
    -- | Mapping from dimensions of nested SegOps to how many full block-sized
    -- chunks the virtualisation loop has; see 'peeledKernelLoop'. Constant dimensions
    -- are not included.
    kernelFullChunksMap :: M.Map [SubExp] (Imp.TExp Int32)
  }

kernelGlobalThreadId, kernelLocalThreadId, kernelBlockId :: KernelConstants -> Imp.TExp Int32
kernelGlobalThreadId = tvExp . kernelGlobalThreadIdVar
kernelLocalThreadId = tvExp . kernelLocalThreadIdVar
kernelBlockId = tvExp . kernelBlockIdVar

keyWithEntryPoint :: Maybe Name -> Name -> Name
keyWithEntryPoint fname key =
  maybe "" (<> ".") fname <> key

allocLocal :: AllocCompiler GPUMem r Imp.KernelOp
allocLocal mem size =
  sOp $ Imp.SharedAlloc mem size

threadAlloc ::
  Pat LetDecMem ->
  SubExp ->
  Space ->
  InKernelGen ()
threadAlloc (Pat [_]) _ ScalarSpace {} =
  -- Handled by the declaration of the memory block, which is then
  -- translated to an actual scalar variable during C code generation.
  pure ()
threadAlloc (Pat [mem]) _ _ =
  compilerLimitationS $ "Cannot allocate memory block " ++ prettyString mem ++ " in kernel thread."
threadAlloc dest _ _ =
  error $ "Invalid target for in-kernel allocation: " ++ show dest

-- | Declare the parameters of a binary operator, and bind its operands (its
-- last parameters) to the given values, each read at the given indices.
bindOperands :: Lambda GPUMem -> [(SubExp, [Imp.TExp Int64])] -> InKernelGen ()
bindOperands lam operands = do
  dLParams $ lambdaParams lam
  forM_ (zip (takeLast (length operands) (lambdaParams lam)) operands) $
    \(p, (v, v_is)) -> copyDWIMFix (paramName p) [] v v_is

updateAcc :: Safety -> VName -> [SubExp] -> [SubExp] -> InKernelGen ()
updateAcc safety acc is vs = sComment "UpdateAcc" $ do
  -- See the ImpGen implementation of UpdateAcc for general notes.
  let is' = map pe64 is
  (c, space, arrs, dims, op) <- lookupAcc acc is'
  let boundsCheck =
        case safety of
          Safe -> sWhen (inBounds (Slice (map DimFix is')) dims)
          _ -> id
  boundsCheck $ case op of
    Nothing ->
      forM_ (zip arrs vs) $ \(arr, v) -> copyDWIMFix arr is' v []
    Just lam -> do
      let operands = map (,[]) vs

      atomics <- kernelAtomics <$> askEnv
      case (space, atomicUpdateLocking atomics lam) of
        (ScalarSpace {}, _) -> do
          -- In this case we are dealing with an array that simply cannot be
          -- shared, and so we do not (and should not) use an atomic. Ideally,
          -- such cases are optimised away before code generation.
          bindOperands lam operands
          forM_ (zip (lambdaParams lam) arrs) $ \(xp, arr) ->
            copyDWIMFix (paramName xp) [] (Var arr) is'
          compileBody' mempty $ lambdaBody lam
          forM_ (zip arrs $ bodyResult $ lambdaBody lam) $ \(arr, r) ->
            copyDWIMFix arr is' (resSubExp r) []
        (_, AtomicPrim f) -> f space arrs is' operands
        (_, AtomicCAS f) -> f space arrs is' operands
        (_, AtomicLocking f) -> do
          c_locks <- M.lookup c . kernelLocks <$> askEnv
          case c_locks of
            Just (Locks locks num_locks) -> do
              let locking =
                    Locking locks 0 1 0 $
                      pure . (`rem` fromIntegral num_locks) . flattenIndex dims
              f locking space arrs is' operands
            Nothing ->
              error $ "Missing locks for " ++ prettyString acc

-- | Retrieve a bookkeeping array.
bookkeepingArray :: Imp.Bookkeeping -> CallKernelGen VName
bookkeepingArray b = do
  mem <- sDeclareMem (desc <> "_mem") (Space "device")
  sOp $ Imp.GetBookkeeping mem b
  sArrayInMem desc int32 (Shape [intConst Int64 $ Imp.bookkeepingSize b]) mem
  where
    desc = case b of
      Imp.BookkeepingCounters -> "counters"
      Imp.BookkeepingLocks -> "locks"

-- | An array of the given number of 32-bit counters, all zero. These are the
-- bookkeeping counters if there are enough of them, so a kernel must reset the
-- counters when it is done using them, by setting them to zero.
zeroedCounters :: Imp.TExp Int64 -> CallKernelGen VName
zeroedCounters n = do
  num_counters <- dPrimV "num_counters" n
  mem <- sDeclareMem "counters_mem" (Space "device")
  counters <- sArrayInMem "counters" int32 (Shape [tvSize num_counters]) mem
  sIf
    (tvExp num_counters .>. fromInteger (Imp.bookkeepingSize Imp.BookkeepingCounters))
    ( do
        sAlloc_ mem (Imp.bytes $ 4 * tvExp num_counters) (Space "device")
        sReplicate counters $ intConst Int32 0
    )
    ( do
        bookkeeping_mem <- sDeclareMem "bookkeeping_counters_mem" (Space "device")
        sOp $ Imp.GetBookkeeping bookkeeping_mem Imp.BookkeepingCounters
        emit $ Imp.SetMem mem bookkeeping_mem (Space "device")
    )
  pure counters

compileThreadExp :: ExpCompiler GPUMem KernelEnv Imp.KernelOp
compileThreadExp (Pat [pe]) (BasicOp (Opaque _ se)) =
  -- Cannot print in GPU code.
  copyDWIM (patElemName pe) [] se []
-- The static arrays stuff does not work inside kernels.
compileThreadExp (Pat [dest]) (BasicOp (ArrayVal vs t)) =
  compileThreadExp (Pat [dest]) (BasicOp (ArrayLit (map Constant vs) (Prim t)))
compileThreadExp (Pat [dest]) (BasicOp (ArrayLit es _)) =
  forM_ (zip [0 ..] es) $ \(i, e) ->
    copyDWIMFix (patElemName dest) [fromIntegral (i :: Int64)] e []
compileThreadExp _ (BasicOp (UpdateAcc safety acc is vs)) =
  updateAcc safety acc is vs
compileThreadExp dest e =
  defCompileExp dest e

-- | Assign iterations of a for-loop to all threads in the kernel.
-- The passed-in function is invoked with the (symbolic) iteration.
-- The body must contain thread-level code.  For multidimensional
-- loops, use 'blockCoverSpace'.
kernelLoop ::
  (IntExp t) =>
  Imp.TExp t ->
  Imp.TExp t ->
  Imp.TExp t ->
  (Imp.TExp t -> InKernelGen ()) ->
  InKernelGen ()
kernelLoop tid num_threads n f =
  localOps threadOperations $
    if n == num_threads
      then f tid
      else do
        num_chunks <- dPrimVE "num_chunks" $ n `ceilDiv` num_threads
        sFor "chunk_i" num_chunks $ \chunk_i -> do
          i <- dPrimVE "i" $ chunk_i * num_threads + tid
          sWhen (i .<. n) $ f i

-- | @peeledKernelLoop tid num_threads num_full_chunks n f@ invokes @f@ on the
-- iterations @tid@, @tid+num_threads@, and so on, below @n@, where
-- @num_full_chunks@ must be @n `quot` num_threads@. Only the final partial
-- chunk is bounds checked, so the body is generated twice; see Note [Peeled
-- block loops]. The body must contain thread-level code.
peeledKernelLoop ::
  (IntExp t) =>
  Imp.TExp t ->
  Imp.TExp t ->
  Imp.TExp t ->
  Imp.TExp t ->
  (Imp.TExp t -> InKernelGen ()) ->
  InKernelGen ()
peeledKernelLoop tid num_threads num_full_chunks n f =
  localOps threadOperations $ do
    sFor "chunk_i" num_full_chunks $ \chunk_i ->
      f =<< dPrimVE "i" (sMinAs (chunk_i * num_threads + tid) (n - 1))
    i <- dPrimVE "i" $ num_full_chunks * num_threads + tid
    sWhen (i .<. n) $ f i
  where
    sMinAs x y = TPrimExp $ BinOpExp (SMin $ expIntType x) (untyped x) (untyped y)

-- | Assign iterations of a for-loop to threads in the threadblock.  The
-- passed-in function is invoked with the (symbolic) iteration.  For
-- multidimensional loops, use 'blockCoverSpace'.
blockLoop ::
  (IntExp t) =>
  Imp.TExp t ->
  (Imp.TExp t -> InKernelGen ()) ->
  InKernelGen ()
blockLoop n f = do
  constants <- kernelConstants <$> askEnv
  let tid = kernelLocalThreadId constants `sExtAs` n
      num_threads = kernelBlockSize constants `sExtAs` n
  if n == num_threads
    then localOps threadOperations $ f tid
    else do
      num_full_chunks <- dPrimVE "num_full_chunks" $ n `quot` num_threads
      peeledKernelLoop tid num_threads num_full_chunks n f

-- | Iterate collectively though a multidimensional space, such that
-- all threads in the block participate.  The passed-in function is
-- invoked with a (symbolic) point in the index space.
blockCoverSpace ::
  (IntExp t) =>
  [Imp.TExp t] ->
  ([Imp.TExp t] -> InKernelGen ()) ->
  InKernelGen ()
blockCoverSpace ds f = do
  constants <- kernelConstants <$> askEnv
  let tblock_size = kernelBlockSize constants
  case splitFromEnd 1 ds of
    -- Optimise the case where the inner dimension of the space is
    -- equal to the block size.
    (ds', [last_d])
      | last_d == (tblock_size `sExtAs` last_d) -> do
          let ltid = kernelLocalThreadId constants `sExtAs` last_d
          sLoopSpace ds' $ \ds_is ->
            f $ ds_is ++ [ltid]
    _ ->
      blockLoop (product ds) $ f . unflattenIndex ds

-- Which fence do we need to protect shared access to this memory space?
fenceForSpace :: Space -> Imp.Fence
fenceForSpace (Space "shared") = Imp.FenceLocal
fenceForSpace _ = Imp.FenceGlobal

-- | If we are touching these arrays, which kind of fence do we need?
fenceForArrays :: [VName] -> InKernelGen Imp.Fence
fenceForArrays = fmap (L.foldl' max Imp.FenceLocal) . mapM need
  where
    need arr =
      fmap (fenceForSpace . entryMemSpace)
        . lookupMemory
        . memLocName
        . entryArrayLoc
        =<< lookupArray arr

isPrimParam :: (Typed p) => Param p -> Bool
isPrimParam = primType . paramType

kernelConstToExp :: Imp.KernelConstExp -> CallKernelGen Imp.Exp
kernelConstToExp = traverse f
  where
    f (Imp.SizeMaxConst c) = do
      v <- dPrimS (nameFromText $ prettyText c) int64
      sOp $ Imp.GetSizeMax v c
      pure v
    f (Imp.SizeConst k c) = do
      v <- dPrimS (nameFromText $ prettyText k) int64
      addTuningParam k $ Just c
      sOp $ Imp.GetSize v k c
      pure v
    f (Imp.SizeUserParam name def) = do
      v <- dPrimS (nameFromText $ prettyText name) int64
      def' <- kernelConstToExp def
      emit $ Imp.GetUserParam v name $ isInt64 def'
      pure v

-- | Run code where threads within a warp communicate directly through shared
-- memory. On OpenCL we rely on lockstep execution make all memory accesses
-- volatile; on CUDA and HIP we explicitly synchronise the warp afterwards with
-- 'Imp.WarpSync'. Like a barrier, this must be reached by all threads of the
-- warp.
warpLocal :: InKernelGen () -> InKernelGen ()
warpLocal m = do
  target <- kernelTarget <$> askEnv
  case target of
    OpenCL -> everythingVolatile m
    CUDA -> m >> sOp Imp.WarpSync
    HIP -> m >> sOp Imp.WarpSync
    -- The lockstep width is 1, so there is nothing to synchronise.
    Metal -> everythingVolatile m

inChunkScan ::
  KernelConstants ->
  Maybe (Imp.TExp Int32 -> Imp.TExp Int32 -> Imp.TExp Bool) ->
  Imp.TExp Int64 ->
  Imp.TExp Int32 ->
  Imp.TExp Int32 ->
  Imp.TExp Bool ->
  [VName] ->
  Imp.Fence ->
  Lambda GPUMem ->
  InKernelGen ()
inChunkScan constants seg_flag arrs_full_size lockstep_width block_size active arrs fence scan_lam = do
  skip_threads <- dPrim "skip_threads"
  let actual_params = lambdaParams scan_lam
      (x_params, y_params) =
        splitAt (length actual_params `div` 2) actual_params
      y_to_x =
        forM_ (zip x_params y_params) $ \(x, y) ->
          copyDWIM (paramName x) [] (Var (paramName y)) []

  -- Set initial y values
  sComment "read input for in-block scan" $
    sWhen active $ do
      zipWithM_ readInitial y_params arrs
      -- Since the final result is expected to be in x_params, we may
      -- need to copy it there for the first thread in the block.
      sWhen (in_block_id .==. 0) y_to_x

  when array_scan barrier

  let op_to_x in_block_thread_active
        | Nothing <- seg_flag =
            localOps threadOperations
              . sWhen in_block_thread_active
              $ compileBody' x_params
              $ lambdaBody scan_lam
        | Just flag_true <- seg_flag = do
            inactive <-
              dPrimVE "inactive" $ flag_true (ltid32 - tvExp skip_threads) ltid32
            sWhen (in_block_thread_active .&&. inactive) $
              forM_ (zip x_params y_params) $ \(x, y) ->
                copyDWIM (paramName x) [] (Var (paramName y)) []
            -- The convoluted control flow is to ensure all threads
            -- hit this barrier (if applicable).
            when array_scan barrier
            localOps threadOperations
              . sWhen in_block_thread_active
              . sUnless inactive
              $ compileBody' x_params
              $ lambdaBody scan_lam

      -- See Note [Failing block-level operators].
      maybeBarrier
        | may_fail = sOp $ Imp.ErrorSync fence mempty
        | otherwise =
            sWhen
              (lockstep_width .<=. tvExp skip_threads)
              barrier

      warpLocal'
        | may_fail = id
        | otherwise = warpLocal

  sComment "in-block scan (hopefully no barriers needed)" $ do
    skip_threads <-- 1
    sWhile (tvExp skip_threads .<. block_size) $ do
      thread_active <-
        dPrimVE "thread_active" $ tvExp skip_threads .<=. in_block_id .&&. active

      warpLocal' $ do
        sWhen thread_active . sComment "read operands" $
          zipWithM_ (readParam (sExt64 $ tvExp skip_threads)) x_params arrs
        sComment "perform operation" $ op_to_x thread_active

      maybeBarrier

      warpLocal' . sWhen thread_active . sComment "write result" $
        sequence_ $
          zipWith3 writeResult x_params y_params arrs

      maybeBarrier

      skip_threads <-- tvExp skip_threads * 2
  where
    block_id = ltid32 `quot` block_size
    in_block_id = ltid32 - block_id * block_size
    ltid32 = kernelLocalThreadId constants
    ltid = sExt64 ltid32
    array_scan = not $ all primType $ lambdaReturnType scan_lam
    barrier = sOp $ Imp.Barrier fence
    may_fail = bodyMayFail $ lambdaBody scan_lam

    readInitial p arr = do
      copyDWIMFix (paramName p) [] (Var arr) [ltid]
      -- An array-typed element is also read @arrs_full_size@ elements along,
      -- by 'readParam', so put it there too.
      unless (isPrimParam p) $
        copyDWIMFix arr [ltid + arrs_full_size] (Var arr) [ltid]

    readParam behind p arr
      | isPrimParam p =
          copyDWIMFix (paramName p) [] (Var arr) [ltid - behind]
      | otherwise =
          copyDWIMFix (paramName p) [] (Var arr) [ltid - behind + arrs_full_size]

    writeResult x y arr = do
      copyDWIMFix arr [ltid] (Var $ paramName x) []
      unless (isPrimParam x) $
        copyDWIMFix arr [ltid + arrs_full_size] (Var $ paramName x) []
      copyDWIM (paramName y) [] (Var $ paramName x) []

-- | 'blockScan' splits the block into chunks of this size, which are scanned
-- separately. The only requirement is that it should not be less than the
-- square root of the block size. With 32, we will work on blocks of size 1024
-- or smaller, which fits every device Troels has seen. Still, it would be nicer
-- if it were a runtime parameter. Some day.
blockScanChunkSize :: (Num a) => a
blockScanChunkSize = 32

-- | Scan the @w@ first elements of the given arrays, in place. @w@ must be at
-- most the thread block size; you'll need to wrap this function in a loop if
-- you want to scan larger arrays.
--
-- An array-typed element is kept twice: at index @i@, where the result is
-- expected, and again at index @i + arrs_full_size@. It is the latter copy that
-- a thread reads as its x operand, because the operator writes its result
-- through its x parameter, which may well be the former. With @k@ chunks, the
-- first @k@ elements are overwritten while computing the per-chunk carry-ins,
-- so they are saved at indexes @arrs_full_size + k@ to @arrs_full_size + 2k@,
-- whose copies are not needed by then. Only the @w@ first elements need be
-- within the /shape/ of the arrays, but the indexes from @arrs_full_size@ to
-- @arrs_full_size + w@ must also be backed by memory; see
-- 'Futhark.CodeGen.ImpGen.GPU.Block.blockScanElems'.
--
-- The callers in "Futhark.CodeGen.ImpGen.GPU.SegScan.TwoPass" and
-- "Futhark.CodeGen.ImpGen.GPU.SegRed" pass arrays whose elements /are/ the x
-- and y parameters of the operator, so for them the copies that keep the two in
-- step are redundant, but harmless.
blockScan ::
  Maybe (Imp.TExp Int32 -> Imp.TExp Int32 -> Imp.TExp Bool) ->
  Imp.TExp Int64 ->
  Imp.TExp Int64 ->
  Lambda GPUMem ->
  [VName] ->
  InKernelGen ()
blockScan seg_flag arrs_full_size w lam arrs = localOps threadOperations $ do
  constants <- kernelConstants <$> askEnv
  renamed_lam <- renameLambda lam

  let ltid32 = kernelLocalThreadId constants
      ltid = sExt64 ltid32
      (x_params, y_params) = splitAt (length arrs) $ lambdaParams lam

  dLParams (lambdaParams lam ++ lambdaParams renamed_lam)

  ltid_in_bounds <- dPrimVE "ltid_in_bounds" $ ltid .<. w

  fence <- fenceForArrays arrs

  -- The scan works by splitting the block into chunks, which are
  -- scanned separately. Typically, these chunks are at most the
  -- lockstep width, which enables barrier-free execution inside them.
  --
  let chunk_size = blockScanChunkSize
      simd_width = kernelWaveSize constants
      chunk_id = ltid32 `quot` chunk_size
      in_chunk_id = ltid32 - chunk_id * chunk_size
      doInChunkScan seg_flag' active =
        inChunkScan
          constants
          seg_flag'
          arrs_full_size
          simd_width
          chunk_size
          active
          arrs
          barrier_fence
      array_scan = not $ all primType $ lambdaReturnType lam
      barrier_fence
        | array_scan = Imp.FenceGlobal
        | otherwise = fence
      barrier = sOp $ Imp.Barrier barrier_fence

      errorsync
        | array_scan =
            sOp $ Imp.ErrorSync Imp.FenceGlobal mempty
        | otherwise =
            sOp $ Imp.ErrorSync Imp.FenceLocal mempty

      writeBlockResult p arr =
        copyDWIMFix arr [sExt64 chunk_id] (Var $ paramName p) []

      readPrevBlockResult p arr =
        copyDWIMFix (paramName p) [] (Var arr) [sExt64 chunk_id - 1]

  doInChunkScan seg_flag ltid_in_bounds lam
  barrier

  -- With more than one chunk, the first 'num_chunks' elements are overwritten
  -- by the chunk results, which are then scanned to produce the carry-ins.
  num_chunks <- dPrimVE "num_chunks" $ sExt32 $ w `ceilDiv` blockScanChunkSize
  let is_first_block = chunk_id .==. 0
      several_chunks = num_chunks .>. 1
      scans_carries = several_chunks .&&. ltid32 .<. num_chunks
  when array_scan $ do
    sComment "save correct values for first block" $
      sWhen scans_carries $
        forM_ (zip x_params arrs) $ \(x, arr) ->
          unless (isPrimParam x) $
            copyDWIMFix arr [arrs_full_size + sExt64 num_chunks + ltid] (Var $ paramName x) []

    barrier

  let last_in_block = in_chunk_id .==. chunk_size - 1
  sComment "last thread of block 'i' writes its result to offset 'i'" $
    sWhen (several_chunks .&&. last_in_block .&&. ltid_in_bounds) $
      everythingVolatile $
        zipWithM_ writeBlockResult x_params arrs

  barrier

  let first_block_seg_flag = do
        flag_true <- seg_flag
        Just $ \from to ->
          flag_true (from * chunk_size + chunk_size - 1) (to * chunk_size + chunk_size - 1)
  sComment
    "scan the first block, after which offset 'i' contains carry-in for block 'i+1'"
    $ doInChunkScan first_block_seg_flag scans_carries renamed_lam

  errorsync

  when array_scan $ do
    sComment "move correct values for first block back a block" $
      sWhen scans_carries $
        forM_ (zip x_params arrs) $ \(x, arr) ->
          unless (isPrimParam x) $
            copyDWIMFix
              arr
              [arrs_full_size + ltid]
              (Var arr)
              [arrs_full_size + sExt64 num_chunks + ltid]

    barrier

  no_carry_in <- dPrimVE "no_carry_in" $ is_first_block .||. bNot ltid_in_bounds

  let read_carry_in = sUnless no_carry_in $ do
        forM_ (zip x_params y_params) $ \(x, y) ->
          copyDWIM (paramName y) [] (Var (paramName x)) []
        zipWithM_ readPrevBlockResult x_params arrs

      op_to_x
        | Nothing <- seg_flag =
            sUnless no_carry_in $ compileBody' x_params $ lambdaBody lam
        | Just flag_true <- seg_flag = do
            inactive <-
              dPrimVE "inactive" $ flag_true (chunk_id * chunk_size - 1) ltid32
            sUnless no_carry_in . sWhen inactive . forM_ (zip x_params y_params) $ \(x, y) ->
              copyDWIM (paramName x) [] (Var (paramName y)) []
            -- The convoluted control flow is to ensure all threads
            -- hit this barrier (if applicable).
            when array_scan barrier
            sUnless no_carry_in $ sUnless inactive $ compileBody' x_params $ lambdaBody lam

      write_final_result =
        forM_ (zip x_params arrs) $ \(p, arr) ->
          copyDWIMFix arr [ltid] (Var $ paramName p) []

  sComment "carry-in for every block except the first" $
    localOps threadOperations $ do
      sComment "read operands" read_carry_in
      sComment "perform operation" op_to_x
      sComment "write final result" $ sUnless no_carry_in write_final_result

  -- See Note [Failing block-level operators].
  sOp $ Imp.ErrorSync barrier_fence mempty

  sComment "restore correct values for first block" $
    sWhen scans_carries $
      forM_ (zip3 x_params y_params arrs) $ \(_x, y, arr) ->
        if isPrimParam y
          then copyDWIMFix arr [ltid] (Var $ paramName y) []
          else copyDWIMFix arr [ltid] (Var arr) [arrs_full_size + ltid]

  barrier

-- | Reduce the @w@ first elements of the given arrays, leaving the result in
-- element zero of each. The others are clobbered.
blockReduce ::
  Imp.TExp Int32 ->
  Lambda GPUMem ->
  [VName] ->
  InKernelGen ()
blockReduce w lam arrs = do
  offset <- dPrim "offset"
  blockReduceWithOffset offset w lam arrs

blockReduceWithOffset ::
  TV Int32 ->
  Imp.TExp Int32 ->
  Lambda GPUMem ->
  [VName] ->
  InKernelGen ()
blockReduceWithOffset offset w lam arrs = do
  constants <- kernelConstants <$> askEnv

  let local_tid = kernelLocalThreadId constants
      may_fail = bodyMayFail $ lambdaBody lam

      errorsync
        | all primType $ lambdaReturnType lam = sOp $ Imp.ErrorSync Imp.FenceLocal mempty
        | otherwise = sOp $ Imp.ErrorSync Imp.FenceGlobal mempty

      readReduceArgument param arr = do
        let i = local_tid + tvExp offset
        copyDWIMFix (paramName param) [] (Var arr) [sExt64 i]

      writeReduceOpResult param arr =
        copyDWIMFix arr [sExt64 local_tid] (Var $ paramName param) []

  let (reduce_acc_params, reduce_arr_params) =
        splitAt (length arrs) $ lambdaParams lam

  skip_waves <- dPrimV "skip_waves" (1 :: Imp.TExp Int32)
  dLParams $ lambdaParams lam

  offset <-- (0 :: Imp.TExp Int32)

  sComment "participating threads read initial accumulator" $
    localOps threadOperations . sWhen (local_tid .<. w) $
      zipWithM_ readReduceArgument reduce_acc_params arrs

  let do_reduce = localOps threadOperations $ do
        sComment "read array element" $
          zipWithM_ readReduceArgument reduce_arr_params arrs
        sComment "apply reduction operation" $
          compileBody' reduce_acc_params $
            lambdaBody lam
        sComment "write result of operation" $
          zipWithM_ writeReduceOpResult reduce_acc_params arrs

      -- See Note [Failing block-level operators].
      wave_size
        | may_fail = 1
        | otherwise = kernelWaveSize constants
      tblock_size = kernelBlockSize constants
      wave_id = local_tid `quot` wave_size
      in_wave_id = local_tid - wave_id * wave_size
      num_waves = (sExt32 tblock_size + wave_size - 1) `quot` wave_size
      arg_in_bounds = local_tid + tvExp offset .<. w

      doing_in_wave_reductions =
        tvExp offset .<. wave_size
      apply_in_in_wave_iteration =
        (in_wave_id .&. (2 * tvExp offset - 1)) .==. 0
      in_wave_reductions = do
        offset <-- (1 :: Imp.TExp Int32)
        sWhile doing_in_wave_reductions $ do
          warpLocal $
            sWhen
              (arg_in_bounds .&&. apply_in_in_wave_iteration)
              do_reduce
          offset <-- tvExp offset * 2

      doing_cross_wave_reductions =
        tvExp skip_waves .<. num_waves
      is_first_thread_in_wave =
        in_wave_id .==. 0
      wave_not_skipped =
        (wave_id .&. (2 * tvExp skip_waves - 1)) .==. 0
      apply_in_cross_wave_iteration =
        arg_in_bounds .&&. is_first_thread_in_wave .&&. wave_not_skipped
      cross_wave_reductions =
        sWhile doing_cross_wave_reductions $ do
          offset <-- tvExp skip_waves * wave_size
          sWhen apply_in_cross_wave_iteration do_reduce
          errorsync
          skip_waves <-- tvExp skip_waves * 2

  unless may_fail in_wave_reductions
  errorsync
  cross_wave_reductions

compileThreadOp :: OpCompiler GPUMem KernelEnv Imp.KernelOp
compileThreadOp pat (Alloc size space) =
  threadAlloc pat size space
compileThreadOp pat _ =
  compilerBugS $ "compileThreadOp: cannot compile rhs of binding " ++ prettyString pat

-- | Perform a scalar write followed by a fence.
writeAtomic ::
  VName ->
  [Imp.TExp Int64] ->
  SubExp ->
  [Imp.TExp Int64] ->
  InKernelGen ()
writeAtomic dst dst_is src src_is = do
  t <- stripArray (length dst_is) <$> lookupType dst
  sLoopSpace (map pe64 (arrayDims t)) $ \is -> do
    let pt = elemType t
    (dst_mem, dst_space, dst_offset) <- fullyIndexArray dst (dst_is ++ is)
    case src_is ++ is of
      [] ->
        sOp . Imp.Atomic dst_space $
          Imp.AtomicWrite pt dst_mem dst_offset (toExp' pt src)
      _ -> do
        tmp <- dPrimSV "tmp" pt
        copyDWIMFix (tvVar tmp) [] src (src_is ++ is)
        sOp . Imp.Atomic dst_space $
          Imp.AtomicWrite pt dst_mem dst_offset (untyped (tvExp tmp))

-- | Locking strategy used for an atomic update.
data Locking = Locking
  { -- | Array containing the lock.
    lockingArray :: VName,
    -- | Value for us to consider the lock free.
    lockingIsUnlocked :: Imp.TExp Int32,
    -- | What to write when we lock it.
    lockingToLock :: Imp.TExp Int32,
    -- | What to write when we unlock it.
    lockingToUnlock :: Imp.TExp Int32,
    -- | A transformation from the logical lock index to the
    -- physical position in the array.  This can also be used
    -- to make the lock array smaller.
    lockingMapping :: [Imp.TExp Int64] -> [Imp.TExp Int64]
  }

-- | A function for generating code for an atomic update.  Assumes
-- that the bucket is in-bounds.  The operands are given with the indices at
-- which they are read.
type DoAtomicUpdate rep r =
  Space ->
  [VName] ->
  [Imp.TExp Int64] ->
  [(SubExp, [Imp.TExp Int64])] ->
  ImpM rep r Imp.KernelOp ()

-- | The mechanism that will be used for performing the atomic update.
-- Approximates how efficient it will be.  Ordered from most to least
-- efficient.
data AtomicUpdate rep r
  = -- | Supported directly by primitive.
    AtomicPrim (DoAtomicUpdate rep r)
  | -- | Can be done by efficient swaps.
    AtomicCAS (DoAtomicUpdate rep r)
  | -- | Requires explicit locking.
    AtomicLocking (Locking -> DoAtomicUpdate rep r)

-- | Is there an atomic t'BinOp' corresponding to this t'BinOp'?
type AtomicBinOp =
  BinOp ->
  Maybe (VName -> VName -> Count Imp.Elements (Imp.TExp Int64) -> Imp.Exp -> Imp.AtomicOp)

-- | Can values of this type be updated with atomic compare-and-swap?
-- Smaller types than 32 bits are emulated with 32-bit
-- compare-and-swap.  We assume that 64-bit compare-and-swap is
-- available if 64-bit atomic addition is, which is not the case for
-- Metal.
casSupported :: AtomicBinOp -> PrimType -> Bool
casSupported atomicBinOp t =
  case primBitSize t of
    64 -> isJust $ atomicBinOp $ Add Int64 OverflowUndef
    bits -> bits `elem` [8, 16, 32]

-- | Do an atomic update corresponding to a binary operator lambda.
atomicUpdateLocking ::
  AtomicBinOp ->
  Lambda GPUMem ->
  AtomicUpdate GPUMem KernelEnv
atomicUpdateLocking atomicBinOp lam
  | Just ops_and_ts <- lamIsBinOp lam,
    all (\(op, t, _, _) -> isJust (atomicBinOp op) || casSupported atomicBinOp t) ops_and_ts =
      primOrCas ops_and_ts $ \space arrs bucket operands -> do
        bindOperands lam operands
        -- If the operator is a vectorised binary operator on single values, we
        -- can use a particularly efficient implementation. If the operator has
        -- an atomic implementation we use that, otherwise it is still a binary
        -- operator which can be implemented by atomic compare-and-swap if 32/64
        -- bits.
        forM_ (zip arrs ops_and_ts) $ \(a, (op, t, x, y)) -> do
          -- Common variables.
          old <- dPrimS "old" t

          (arr', _a_space, bucket_offset) <- fullyIndexArray a bucket

          case opHasAtomicSupport space old arr' bucket_offset op of
            Just f -> sOp $ f $ Imp.var y t
            Nothing ->
              atomicUpdateCAS space t a old bucket x $
                x <~~ Imp.BinOpExp op (Imp.var x t) (Imp.var y t)
  where
    opHasAtomicSupport space old arr' bucket' bop = do
      let atomic f = Imp.Atomic space . f old arr' bucket'
      atomic <$> atomicBinOp bop

    primOrCas ops
      | all isPrim ops = AtomicPrim
      | otherwise = AtomicCAS

    -- Only operators of at least 32-bit integers are actually truly atomic with
    -- our current GPU backends - the rest are emulated with CAS-loops in their
    -- implementation.
    isPrim (op, _, _, _) =
      isJust (atomicBinOp op)
        && primByteSize (binOpType op) >= (4 :: Int)

-- If the operator functions purely on single single values, we can use an
-- implementation based on CAS, no matter what the operator does.
atomicUpdateLocking atomicBinOp op
  | [Prim t] <- lambdaReturnType op,
    [xp, _] <- lambdaParams op,
    casSupported atomicBinOp t = AtomicCAS $ \space [arr] bucket operands -> do
      bindOperands op operands
      old <- dPrimS "old" t
      atomicUpdateCAS space t arr old bucket (paramName xp) $
        compileBody' [xp] (lambdaBody op)
atomicUpdateLocking _ op = AtomicLocking $ \locking space arrs bucket operands -> do
  old <- dPrim "old"
  continue <- dPrimVol "continue" Bool true

  -- Correctly index into locks.
  (locks', _locks_space, locks_offset) <-
    fullyIndexArray (lockingArray locking) $ lockingMapping locking bucket

  -- Critical section
  let try_acquire_lock =
        sOp $
          Imp.Atomic space $
            Imp.AtomicCmpXchg
              int32
              (tvVar old)
              locks'
              locks_offset
              (untyped $ lockingIsUnlocked locking)
              (untyped $ lockingToLock locking)
      lock_acquired = tvExp old .==. lockingIsUnlocked locking
      -- Even the releasing is done with an atomic rather than a
      -- simple write, for memory coherency reasons.
      release_lock =
        sOp $
          Imp.Atomic space $
            Imp.AtomicCmpXchg
              int32
              (tvVar old)
              locks'
              locks_offset
              (untyped $ lockingToLock locking)
              (untyped $ lockingToUnlock locking)
      break_loop = continue <-- false

  -- Preparing parameters. We bind the operands, and copy the current value to
  -- the accumulator parameters. The operands are bound only once the lock is
  -- held, because the operands of an accumulator operator may be stored in
  -- memory shared by all updates of the same bucket (see 'onYParam' in
  -- "Futhark.Pass.ExplicitAllocations").
  --
  -- Note the use of 'everythingVolatile' when reading and writing the
  -- buckets.  This was necessary to ensure correct execution on a
  -- newer NVIDIA GPU (RTX 2080).  The 'volatile' modifiers likely
  -- make the writes pass through the (SM-local) L1 cache, which is
  -- necessary here, because we are really doing device-wide
  -- synchronisation without atomics (naughty!).
  let (acc_params, _arr_params) = splitAt (length arrs) $ lambdaParams op
      bind_acc_params =
        everythingVolatile $
          sComment "bind lhs" $
            forM_ (zip acc_params arrs) $ \(acc_p, arr) ->
              copyDWIMFix (paramName acc_p) [] (Var arr) bucket

  let op_body =
        sComment "execute operation" $
          compileBody' acc_params $
            lambdaBody op

      do_hist =
        everythingVolatile $
          sComment "update global result" $
            zipWithM_ (writeArray bucket) arrs $
              map (Var . paramName) acc_params

  -- Entering and leaving the critical section is done with an atomic
  -- compare-and-exchange, but that orders only the lock word itself.
  -- The writes are ordered by the fence that 'writeAtomic' emits, but
  -- the reads need one here: without it the memory model permits them
  -- to be served from a stale cache, so the value we combine with is
  -- the one from before the previous lock holder ran, and that
  -- holder's update is lost.
  let acquire_fence =
        sOp . Imp.MemFence $
          case space of
            Space "shared" -> Imp.FenceLocal
            _ -> Imp.FenceGlobal

  -- While-loop: Try to insert your value
  sWhile (tvExp continue) $ do
    try_acquire_lock
    sWhen lock_acquired $ do
      acquire_fence
      bindOperands op operands
      bind_acc_params
      -- A thread whose operator fails must still release the lock, or other
      -- threads would wait for it forever.
      update <- collect $ op_body >> do_hist
      on_failure <- collect release_lock
      emit $ Imp.OnFailure update on_failure
      release_lock
      break_loop
  where
    writeArray bucket arr val = writeAtomic arr bucket val []

atomicUpdateCAS ::
  Space ->
  PrimType ->
  VName ->
  VName ->
  [Imp.TExp Int64] ->
  VName ->
  InKernelGen () ->
  InKernelGen ()
atomicUpdateCAS space t arr old bucket x do_op = do
  -- Code generation target:
  --
  -- old = d_his[idx];
  -- do {
  --   assumed = old;
  --   x = do_op(assumed, y);
  --   old = atomicCAS(&d_his[idx], assumed, tmp);
  -- } while(assumed != old);
  assumed <- dPrimS "assumed" t
  run_loop <- dPrimV "run_loop" true

  -- XXX: CUDA may generate really bad code if this is not a volatile
  -- read.  Unclear why.  The later reads are volatile, so maybe
  -- that's it.
  everythingVolatile $ copyDWIMFix old [] (Var arr) bucket

  (arr', _a_space, bucket_offset) <- fullyIndexArray arr bucket

  -- While-loop: Try to insert your value
  let (toBits, fromBits) =
        case t of
          FloatType ft ->
            ( Imp.ConvOpExp (FPToBits ft),
              Imp.ConvOpExp (BitsToFP ft)
            )
          _ -> (id, id)

      int = case primBitSize t of
        8 -> int8
        16 -> int16
        32 -> int32
        64 -> int64
        _ -> error "impossible integer bit size"

  sWhile (tvExp run_loop) $ do
    assumed <~~ Imp.var old t
    x <~~ Imp.var assumed t
    do_op
    old_bits_v <- newVName "old_bits"
    dPrim_ old_bits_v int
    let old_bits = Imp.var old_bits_v int
    sOp . Imp.Atomic space $
      Imp.AtomicCmpXchg
        int
        old_bits_v
        arr'
        bucket_offset
        (toBits (Imp.var assumed t))
        (toBits (Imp.var x t))
    old <~~ fromBits old_bits
    let won = CmpOpExp (CmpEq int) (toBits (Imp.var assumed t)) old_bits
    sWhen (isBool won) (run_loop <-- false)

computeKernelUses ::
  (FreeIn a) =>
  a ->
  [VName] ->
  CallKernelGen [Imp.KernelUse]
computeKernelUses kernel_body bound_in_kernel = do
  let actually_free = freeIn kernel_body `namesSubtract` namesFromList bound_in_kernel
  -- Compute the variables that we need to pass to the kernel.
  nubOrd <$> readsFromSet actually_free

readsFromSet :: Names -> CallKernelGen [Imp.KernelUse]
readsFromSet = fmap catMaybes . mapM f . namesToList
  where
    f var = do
      t <- lookupType var
      vtable <- getVTable
      case t of
        Array {} -> pure Nothing
        Acc {} -> pure Nothing
        Mem (Space "shared") -> pure Nothing
        Mem {} -> pure $ Just $ Imp.MemoryUse var
        Prim bt ->
          isConstExp vtable (Imp.var var bt) >>= \case
            Just ce -> pure $ Just $ Imp.ConstUse var ce
            Nothing -> pure $ Just $ Imp.ScalarUse var bt

isConstExp ::
  VTable GPUMem ->
  Imp.Exp ->
  ImpM rep r op (Maybe Imp.KernelConstExp)
isConstExp vtable size = do
  fname <- askFunction
  let onLeaf name _ = lookupConstExp name
      lookupConstExp name =
        constExp =<< hasExp =<< M.lookup name vtable
      constExp (Op (Inner (SizeOp (GetSize key c)))) =
        Just $ LeafExp (Imp.SizeConst (keyWithEntryPoint fname key) c) int32
      constExp (Op (Inner (SizeOp (GetSizeMax c)))) =
        Just $ LeafExp (Imp.SizeMaxConst c) int32
      constExp e = primExpFromExp lookupConstExp e
  pure $ replaceInPrimExpM onLeaf size
  where
    hasExp (ArrayVar e _) = e
    hasExp (AccVar e _) = e
    hasExp (ScalarVar e _) = e
    hasExp (MemVar e _) = e

kernelInitialisationSimple ::
  Count NumBlocks SubExp ->
  Count BlockSize SubExp ->
  CallKernelGen (KernelConstants, InKernelGen ())
kernelInitialisationSimple num_tblocks tblock_size = do
  global_tid <- newVName "global_tid"
  local_tid <- newVName "local_tid"
  tblock_id <- newVName "block_id"
  wave_size <- newVName "wave_size"
  inner_tblock_size <- newVName "tblock_size"
  let num_tblocks' = Imp.pe64 (unCount num_tblocks)
      tblock_size' = Imp.pe64 (unCount tblock_size)
      constants =
        KernelConstants
          { kernelGlobalThreadIdVar = mkTV global_tid,
            kernelLocalThreadIdVar = mkTV local_tid,
            kernelBlockIdVar = mkTV tblock_id,
            kernelNumBlocksCount = num_tblocks,
            kernelBlockSizeCount = tblock_size,
            kernelNumBlocks = num_tblocks',
            kernelBlockSize = tblock_size',
            kernelNumThreads = sExt32 (tblock_size' * num_tblocks'),
            kernelWaveSize = Imp.le32 wave_size,
            kernelLocalIdMap = mempty,
            kernelFullChunksMap = mempty
          }

  let set_constants = do
        dPrim_ local_tid int32
        dPrim_ inner_tblock_size int32
        dPrim_ wave_size int32
        dPrim_ tblock_id int32

        sOp (Imp.GetLocalId local_tid 0)
        sOp (Imp.GetLocalSize inner_tblock_size 0)
        sOp (Imp.GetLockstepWidth wave_size)
        sOp (Imp.GetBlockId tblock_id 0)
        dPrimV_ global_tid $ le32 tblock_id * le32 inner_tblock_size + le32 local_tid

  pure (constants, set_constants)

isActive :: [(VName, SubExp)] -> Imp.TExp Bool
isActive limit = case actives of
  [] -> true
  x : xs -> foldl (.&&.) x xs
  where
    (is, ws) = unzip limit
    actives = zipWith active is $ map pe64 ws
    active i = (Imp.le64 i .<.)

-- | Change every memory block to be in the global address space,
-- except those who are in the shared memory space.  This only affects
-- generated code - we still need to make sure that the memory is
-- actually present on the device (and declared as variables in the
-- kernel).
makeAllMemoryGlobal :: CallKernelGen a -> CallKernelGen a
makeAllMemoryGlobal =
  localDefaultSpace (Imp.Space "global") . localVTable (M.map globalMemory)
  where
    globalMemory (MemVar _ entry)
      | entryMemSpace entry /= Space "shared" =
          MemVar Nothing entry {entryMemSpace = Imp.Space "global"}
    globalMemory entry =
      entry

simpleKernelBlocks ::
  Imp.TExp Int64 ->
  Imp.TExp Int64 ->
  CallKernelGen (Imp.TExp Int32, Count NumBlocks SubExp, Count BlockSize SubExp)
simpleKernelBlocks max_num_tblocks kernel_size = do
  tblock_size <- dPrim "tblock_size"
  fname <- askFunction
  let tblock_size_key = keyWithEntryPoint fname $ nameFromText $ prettyText $ tvVar tblock_size
  addTuningParam tblock_size_key $ Just Imp.SizeThreadBlock
  sOp $ Imp.GetSize (tvVar tblock_size) tblock_size_key Imp.SizeThreadBlock
  virt_num_tblocks <- dPrimVE "virt_num_tblocks" $ kernel_size `ceilDiv` tvExp tblock_size
  num_tblocks <- dPrimV "num_tblocks" $ virt_num_tblocks `sMin64` max_num_tblocks
  pure (sExt32 virt_num_tblocks, Count $ tvSize num_tblocks, Count $ tvSize tblock_size)

simpleKernelConstants ::
  Imp.TExp Int64 ->
  Name ->
  CallKernelGen
    ( (Imp.TExp Int64 -> InKernelGen ()) -> InKernelGen (),
      KernelConstants
    )
simpleKernelConstants kernel_size desc = do
  -- For performance reasons, codegen assumes that the thread count is
  -- never more than will fit in an i32.  This means we need to cap
  -- the number of blocks here.  The cap is set much higher than any
  -- GPU will possibly need.  Feel free to come back and laugh at me
  -- in the future.
  let max_num_tblocks = 1024 * 1024
  thread_gtid <- newVName $ desc <> "_gtid"
  thread_ltid <- newVName $ desc <> "_ltid"
  tblock_id <- newVName $ desc <> "_gid"
  inner_tblock_size <- newVName "tblock_size"
  (virt_num_tblocks, num_tblocks, tblock_size) <-
    simpleKernelBlocks max_num_tblocks kernel_size
  let tblock_size' = Imp.pe64 $ unCount tblock_size
      num_tblocks' = Imp.pe64 $ unCount num_tblocks

      constants =
        KernelConstants
          { kernelGlobalThreadIdVar = mkTV thread_gtid,
            kernelLocalThreadIdVar = mkTV thread_ltid,
            kernelBlockIdVar = mkTV tblock_id,
            kernelNumBlocksCount = num_tblocks,
            kernelBlockSizeCount = tblock_size,
            kernelNumBlocks = num_tblocks',
            kernelBlockSize = tblock_size',
            kernelNumThreads = sExt32 (tblock_size' * num_tblocks'),
            kernelWaveSize = 0,
            kernelLocalIdMap = mempty,
            kernelFullChunksMap = mempty
          }

      wrapKernel m = do
        dPrim_ thread_ltid int32
        dPrim_ inner_tblock_size int32
        dPrim_ tblock_id int32
        sOp (Imp.GetLocalId thread_ltid 0)
        sOp (Imp.GetLocalSize inner_tblock_size 0)
        sOp (Imp.GetBlockId tblock_id 0)
        dPrimV_ thread_gtid $ le32 tblock_id * le32 inner_tblock_size + le32 thread_ltid
        virtualiseBlocks SegVirt virt_num_tblocks $ \virt_tblock_id -> do
          global_tid <-
            dPrimVE "global_tid" $
              sExt64 virt_tblock_id * sExt64 (le32 inner_tblock_size)
                + sExt64 (kernelLocalThreadId constants)
          m global_tid

  pure (wrapKernel, constants)

-- | For many kernels, we may not have enough physical blocks to cover
-- the logical iteration space.  Some blocks thus have to perform
-- double duty; we put an outer loop to accomplish this.  The
-- advantage over just launching a bazillion threads is that the cost
-- of memory expansion should be proportional to the number of
-- *physical* threads (hardware parallelism), not the amount of
-- application parallelism.
virtualiseBlocks ::
  SegVirt ->
  Imp.TExp Int32 ->
  (Imp.TExp Int32 -> InKernelGen ()) ->
  InKernelGen ()
virtualiseBlocks SegVirt required_blocks m = do
  constants <- kernelConstants <$> askEnv
  phys_tblock_id <- dPrim "phys_tblock_id"
  sOp $ Imp.GetBlockId (tvVar phys_tblock_id) 0
  iterations <-
    dPrimVE "iterations" $
      (required_blocks - tvExp phys_tblock_id) `ceilDiv` sExt32 (kernelNumBlocks constants)

  sFor "i" iterations $ \i -> do
    m . tvExp
      =<< dPrimV
        "virt_tblock_id"
        (tvExp phys_tblock_id + i * sExt32 (kernelNumBlocks constants))
    -- Make sure the virtual block is actually done before we let
    -- another virtual block have its way with it.
    sOp $ Imp.ErrorSync Imp.FenceGlobal mempty
virtualiseBlocks _ _ m =
  m . tvExp . kernelBlockIdVar . kernelConstants =<< askEnv

-- | Various extra configuration of the kernel being generated.
data KernelAttrs = KernelAttrs
  { -- | Can this kernel execute correctly even if previous kernels failed?
    kAttrFailureTolerant :: Bool,
    -- | Does whatever launch this kernel check for shared memory capacity itself?
    kAttrCheckSharedMemory :: Bool,
    -- | Number of blocks.
    kAttrNumBlocks :: Count NumBlocks SubExp,
    -- | Block size.
    kAttrBlockSize :: Count BlockSize SubExp,
    -- | Variables that are specially in scope inside the kernel.
    -- Operationally, these will be available at kernel compile time
    -- (which happens at run-time, with access to machine-specific
    -- information).
    kAttrConstExps :: M.Map VName Imp.KernelConstExp
  }

-- | The default kernel attributes.
defKernelAttrs ::
  Count NumBlocks SubExp ->
  Count BlockSize SubExp ->
  KernelAttrs
defKernelAttrs num_tblocks tblock_size =
  KernelAttrs
    { kAttrFailureTolerant = False,
      kAttrCheckSharedMemory = True,
      kAttrNumBlocks = num_tblocks,
      kAttrBlockSize = tblock_size,
      kAttrConstExps = mempty
    }

-- | Retrieve a size of the given size class and put it in a variable
-- with the given name.
getSize :: Name -> SizeClass -> CallKernelGen (TV Int64)
getSize desc size_class = do
  v <- dPrim desc
  fname <- askFunction
  let v_key = keyWithEntryPoint fname $ nameFromText $ prettyText $ tvVar v
  addTuningParam v_key $ Just size_class
  sOp $ Imp.GetSize (tvVar v) v_key size_class
  pure v

-- | Compute kernel attributes from 'SegLevel'; including synthesising
-- block-size and thread count if no grid is provided.
lvlKernelAttrs :: SegLevel -> CallKernelGen KernelAttrs
lvlKernelAttrs lvl =
  case lvl of
    SegThread _ Nothing -> mkGrid
    SegThread _ (Just (KernelGrid num_tblocks tblock_size)) ->
      pure $ defKernelAttrs num_tblocks tblock_size
    SegBlock _ Nothing -> mkGrid
    SegBlock _ (Just (KernelGrid num_tblocks tblock_size)) ->
      pure $ defKernelAttrs num_tblocks tblock_size
    SegThreadInBlock {} ->
      error "lvlKernelAttrs: SegThreadInBlock"
  where
    mkGrid = do
      tblock_size <- getSize "tblock_size" Imp.SizeThreadBlock
      num_tblocks <- getSize "num_tblocks" Imp.SizeGrid
      pure $ defKernelAttrs (Count $ tvSize num_tblocks) (Count $ tvSize tblock_size)

sKernel ::
  Operations GPUMem KernelEnv Imp.KernelOp ->
  (KernelConstants -> Imp.TExp Int64) ->
  Name ->
  VName ->
  KernelAttrs ->
  InKernelGen () ->
  CallKernelGen ()
sKernel ops flatf name v attrs f = do
  (constants, set_constants) <-
    kernelInitialisationSimple (kAttrNumBlocks attrs) (kAttrBlockSize attrs)
  name' <- nameForFun $ name <> "_" <> nameFromString (show (baseTag v))
  sKernelOp attrs constants ops name' $ do
    set_constants
    dPrimV_ v $ flatf constants
    f

sKernelThread ::
  Name ->
  VName ->
  KernelAttrs ->
  InKernelGen () ->
  CallKernelGen ()
sKernelThread = sKernel threadOperations $ sExt64 . kernelGlobalThreadId

sKernelOp ::
  KernelAttrs ->
  KernelConstants ->
  Operations GPUMem KernelEnv Imp.KernelOp ->
  Name ->
  InKernelGen () ->
  CallKernelGen ()
sKernelOp attrs constants ops name m = do
  HostEnv atomics target locks <- askEnv
  body <- makeAllMemoryGlobal $ subImpM_ (KernelEnv atomics target constants locks) ops m
  uses <- computeKernelUses body $ M.keys $ kAttrConstExps attrs
  tblock_size <- onBlockSize $ kernelBlockSize constants
  -- XXX: the provenance of the kernel itself is usually boring (it just points
  -- to somewhere in /prelude), so try to synthesize it from the body instead.
  -- It may be that we should do this earlier in the compiler.
  let p = Imp.foldProvenances (const mempty) body
  when (p /= mempty) $ emit $ Imp.Meta $ Imp.MetaProvenance p
  emit . Imp.Op . Imp.CallKernel $
    Imp.Kernel
      { Imp.kernelBody = body,
        Imp.kernelUses = uses <> map constToUse (M.toList (kAttrConstExps attrs)),
        Imp.kernelNumBlocks = [untyped $ kernelNumBlocks constants],
        Imp.kernelBlockSize = [tblock_size],
        Imp.kernelName = name,
        Imp.kernelFailureTolerant = kAttrFailureTolerant attrs,
        Imp.kernelCheckSharedMemory = kAttrCheckSharedMemory attrs
      }
  where
    -- Figure out if this expression actually corresponds to a
    -- KernelConst.
    onBlockSize e = do
      vtable <- getVTable
      x <- isConstExp vtable $ untyped e
      pure $
        case x of
          Just kc -> Right kc
          _ -> Left $ untyped e

    constToUse (v, e) = Imp.ConstUse v e

sKernelFailureTolerant ::
  Bool ->
  Operations GPUMem KernelEnv Imp.KernelOp ->
  KernelConstants ->
  Name ->
  InKernelGen () ->
  CallKernelGen ()
sKernelFailureTolerant tol ops constants name m = do
  sKernelOp attrs constants ops name m
  where
    attrs =
      ( defKernelAttrs
          (kernelNumBlocksCount constants)
          (kernelBlockSizeCount constants)
      )
        { kAttrFailureTolerant = tol
        }

threadOperations :: Operations GPUMem KernelEnv Imp.KernelOp
threadOperations =
  (defaultOperations compileThreadOp)
    { opsCopyCompiler = lmadCopy,
      opsExpCompiler = compileThreadExp,
      opsStmsCompiler = \_ -> defCompileStms mempty,
      opsAllocCompilers =
        M.fromList [(Space "shared", allocLocal)]
    }

-- | Perform a Replicate with a kernel.
sReplicateKernel :: VName -> SubExp -> CallKernelGen ()
sReplicateKernel arr se = do
  t <- subExpType se
  ds <- dropLast (arrayRank t) . arrayDims <$> lookupType arr

  let dims = map pe64 $ ds ++ arrayDims t
  n <- dPrimVE "replicate_n" $ product $ map sExt64 dims
  (virtualise, constants) <- simpleKernelConstants n "replicate"

  fname <- askFunction
  let name =
        keyWithEntryPoint fname $
          "replicate_"
            <> nameFromString (show (baseTag $ tvVar $ kernelGlobalThreadIdVar constants))

  sKernelFailureTolerant True threadOperations constants name $
    virtualise $ \gtid -> do
      is' <- dIndexSpace' "rep_i" dims gtid
      sWhen (gtid .<. n) $
        copyDWIMFix arr is' se $
          drop (length ds) is'

replicateName :: PrimType -> String
replicateName bt = "replicate_" ++ prettyString bt

replicateForType :: PrimType -> CallKernelGen Name
replicateForType bt = do
  let fname = nameFromString $ "builtin#" <> replicateName bt

  exists <- hasFunction fname
  unless exists $ do
    mem <- newVName "mem"
    num_elems <- newVName "num_elems"
    val <- newVName "val"

    let params =
          [ Imp.MemParam mem (Space "device"),
            Imp.ScalarParam num_elems int64,
            Imp.ScalarParam val bt
          ]
        shape = Shape [Var num_elems]
    function fname [] params $ do
      arr <-
        sArray "arr" bt shape mem $ LMAD.iota 0 $ map pe64 $ shapeDims shape
      sReplicateKernel arr $ Var val

  pure fname

replicateIsFill :: VName -> SubExp -> CallKernelGen (Maybe (CallKernelGen ()))
replicateIsFill arr v = do
  ArrayEntry (MemLoc arr_mem arr_shape arr_lmad) _ <- lookupArray arr
  v_t <- subExpType v
  case v_t of
    Prim v_t'
      | LMAD.isDirect arr_lmad -> pure $
          Just $ do
            fname <- replicateForType v_t'
            emit $
              Imp.Call
                []
                fname
                [ Imp.MemArg arr_mem,
                  Imp.ExpArg $ untyped $ product $ map pe64 arr_shape,
                  Imp.ExpArg $ toExp' v_t' v
                ]
    _ -> pure Nothing

-- | Perform a Replicate with a kernel.
sReplicate :: VName -> SubExp -> CallKernelGen ()
sReplicate arr se = do
  -- If the replicate is of a particularly common and simple form
  -- (morally a memset()/fill), then we use a common function.
  is_fill <- replicateIsFill arr se

  case is_fill of
    Just m -> m
    Nothing -> sReplicateKernel arr se

-- | Perform an Iota with a kernel.
sIotaKernel ::
  VName ->
  Imp.TExp Int64 ->
  Imp.Exp ->
  Imp.Exp ->
  IntType ->
  CallKernelGen ()
sIotaKernel arr n x s et = do
  destloc <- entryArrayLoc <$> lookupArray arr
  (virtualise, constants) <- simpleKernelConstants n "iota"

  fname <- askFunction
  let name =
        keyWithEntryPoint fname $
          nameFromString $
            "iota_"
              ++ prettyString et
              ++ "_"
              ++ show (baseTag $ tvVar $ kernelGlobalThreadIdVar constants)

  sKernelFailureTolerant True threadOperations constants name $
    virtualise $ \gtid ->
      sWhen (gtid .<. n) $ do
        (destmem, destspace, destidx) <- fullyIndexArray' destloc [gtid]

        emit $
          Imp.Write destmem destidx (IntType et) destspace Imp.Nonvolatile $
            BinOpExp
              (Add et OverflowWrap)
              (BinOpExp (Mul et OverflowWrap) (Imp.sExt et $ untyped gtid) s)
              x

iotaName :: IntType -> String
iotaName bt = "iota_" ++ prettyString bt

iotaForType :: IntType -> CallKernelGen Name
iotaForType bt = do
  let fname = nameFromString $ "builtin#" <> iotaName bt

  exists <- hasFunction fname
  unless exists $ do
    mem <- newVName "mem"
    n <- newVName "n"
    x <- newVName "x"
    s <- newVName "s"

    let params =
          [ Imp.MemParam mem (Space "device"),
            Imp.ScalarParam n int64,
            Imp.ScalarParam x $ IntType bt,
            Imp.ScalarParam s $ IntType bt
          ]
        shape = Shape [Var n]
        n' = Imp.le64 n
        x' = Imp.var x $ IntType bt
        s' = Imp.var s $ IntType bt

    function fname [] params $ do
      arr <-
        sArray "arr" (IntType bt) shape mem $
          LMAD.iota 0 (map pe64 (shapeDims shape))
      sIotaKernel arr n' x' s' bt

  pure fname

-- | Perform an Iota with a kernel.
sIota ::
  VName ->
  Imp.TExp Int64 ->
  Imp.Exp ->
  Imp.Exp ->
  IntType ->
  CallKernelGen ()
sIota arr n x s et = do
  ArrayEntry (MemLoc arr_mem _ arr_lmad) _ <- lookupArray arr
  if LMAD.isDirect arr_lmad
    then do
      fname <- iotaForType et
      emit $
        Imp.Call
          []
          fname
          [Imp.MemArg arr_mem, Imp.ExpArg $ untyped n, Imp.ExpArg x, Imp.ExpArg s]
    else sIotaKernel arr n x s et

compileThreadResult ::
  SegSpace ->
  PatElem LetDecMem ->
  KernelResult ->
  InKernelGen ()
compileThreadResult _ _ RegTileReturns {} =
  compilerLimitationS "compileThreadResult: RegTileReturns not yet handled."
compileThreadResult space pe (Returns _ _ what) = do
  let is = map (Imp.le64 . fst) $ unSegSpace space
  copyDWIMFix (patElemName pe) is what []
compileThreadResult _ _ TileReturns {} =
  compilerBugS "compileThreadResult: TileReturns unhandled."

-- Note [Peeled block loops]
--
-- When the threads of a block cover an iteration space larger than the block
-- (virtualised SegOps), each thread handles one iteration per block-sized
-- chunk, and only the final chunk can be partial. A bounds check in every chunk
-- keeps the kernel compiler from overlapping the memory accesses of consecutive
-- chunks, which makes memory-bound loops considerably slower.
-- 'peeledKernelLoop' therefore runs the full chunks without a check, and
-- generates the body again for the final chunk, with a bounds check.
--
-- A bounds check also tells the kernel compiler that the iteration is in
-- bounds, which lets it remove checks in the body that follow from it, such as
-- those of accumulator updates, which likewise keep memory accesses from
-- overlapping. To retain that information, the iteration is clamped to @n-1@ in
-- the full chunks, which does not change its value. This is a bit of a hack,
-- but it seems robust.
--
-- For the same reason, the number of full chunks should be computed in the
-- kernel when it is a constant, rather than be passed in as a kernel argument,
-- so that the kernel compiler can unroll the loop. This is why
-- 'kernelFullChunksMap' does not contain constant dimensions.

-- Note [Failing block-level operators]
--
-- Nothing prevents reduction/scan operators from having arbitrary assertions
-- inside them, which is a bit complicated to handle due to the intricate
-- synchronisation we perform during collective block-level reductions and
-- scans.
--
-- The problem is that we implement failures by jumping to the next
-- 'Imp.ErrorSync' in the program text, so no other barrier, nor the warp-level
-- synchronisation of 'warpLocal', must occur in between (see "Bounds Checking
-- on GPU", HLPP '20). In 'blockReduce' and 'blockScan', we handle operators
-- that may fail ('bodyMayFail') by skipping the warp-level phase (which is just
-- an optimisation anyway) and following each application with an
-- 'Imp.ErrorSync' in the same iteration. For operators that cannot fail, an
-- 'Imp.ErrorSync' is just a barrier.
