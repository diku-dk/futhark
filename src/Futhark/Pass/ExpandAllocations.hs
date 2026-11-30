{-# LANGUAGE TypeFamilies #-}

-- | Expand allocations inside of maps when possible.
module Futhark.Pass.ExpandAllocations (expandAllocations) where

import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State
import Control.Monad.Writer
import Data.Bifunctor
import Data.Either (rights)
import Data.List (find)
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Sequence qualified as Seq
import Futhark.Analysis.Alias as Alias
import Futhark.Analysis.SymbolTable qualified as ST
import Futhark.Error
import Futhark.IR
import Futhark.IR.GPU.Simplify qualified as GPU
import Futhark.IR.GPUMem
import Futhark.IR.Mem.LMAD qualified as LMAD
import Futhark.MonadFreshNames
import Futhark.Optimise.Simplify.Rep (addScopeWisdom)
import Futhark.Pass
import Futhark.Pass.AddGrid (mkVirtGrid)
import Futhark.Pass.ExplicitAllocations.GPU (explicitAllocationsInStms)
import Futhark.Pass.Flatten.Builtins (mkSegSpace)
import Futhark.Tools
import Futhark.Transform.CopyPropagate (copyPropagateInFun)
import Futhark.Transform.Rename (renamePat, renameStm)
import Futhark.Transform.Substitute
import Futhark.Util (mapAccumLM)
import Prelude hiding (quot)

-- | The memory expansion pass definition.
expandAllocations :: Pass GPUMem GPUMem
expandAllocations =
  Pass "expand allocations" "Expand allocations" $
    \prog -> do
      consts' <-
        modifyNameSource $
          limitationOnLeft
            . runStateT (runReaderT (transformStms (progConsts prog)) mempty)
      funs' <- mapM (transformFunDef $ scopeOf consts') (progFuns prog)
      pure $ prog {progConsts = consts', progFuns = funs'}

-- Cannot use intraproceduralTransformation because it might create
-- duplicate size keys (which are not fixed by renamer, and size
-- keys must currently be globally unique).

type ExpandM = ReaderT (Scope GPUMem) (StateT VNameSource (Either String))

limitationOnLeft :: Either String a -> a
limitationOnLeft = either compilerLimitationS id

transformFunDef ::
  Scope GPUMem ->
  FunDef GPUMem ->
  PassM (FunDef GPUMem)
transformFunDef scope fundec = do
  body' <- modifyNameSource $ limitationOnLeft . runStateT (runReaderT m mempty)
  copyPropagateInFun
    simpleGPUMem
    (ST.fromScope (addScopeWisdom scope))
    fundec {funDefBody = body'}
  where
    m =
      localScope scope $
        inScopeOf fundec $
          transformBody $
            funDefBody fundec

transformBody :: Body GPUMem -> ExpandM (Body GPUMem)
transformBody (Body () stms res) = Body () <$> transformStms stms <*> pure res

transformLambda :: Lambda GPUMem -> ExpandM (Lambda GPUMem)
transformLambda (Lambda params ret body) =
  Lambda params ret
    <$> localScope (scopeOfLParams params) (transformBody body)

transformStms :: Stms GPUMem -> ExpandM (Stms GPUMem)
transformStms stms =
  inScopeOf stms $ mconcat <$> mapM transformStm (stmsToList stms)

transformStm :: Stm GPUMem -> ExpandM (Stms GPUMem)
-- It is possible that we are unable to expand allocations in some
-- code versions.  If so, we can remove the offending branch.  Only if
-- all versions fail do we propagate the error.
-- FIXME: this can remove safety checks if the default branch fails!
transformStm (Let pat aux (Match cond cases defbody (MatchDec ts MatchEquiv))) = do
  let onCase (Case vs body) =
        (Right . Case vs <$> transformBody body) `catchError` (pure . Left)
  cases' <- rights <$> mapM onCase cases
  defbody' <- (Right <$> transformBody defbody) `catchError` (pure . Left)
  case (cases', defbody') of
    ([], Left e) ->
      throwError e
    (_ : _, Left _) ->
      pure $ oneStm $ Let pat aux $ Match cond (init cases') (caseBody $ last cases') (MatchDec ts MatchEquiv)
    (_, Right defbody'') ->
      pure $ oneStm $ Let pat aux $ Match cond cases' defbody'' (MatchDec ts MatchEquiv)
transformStm (Let pat aux e) = do
  (stms, e') <- transformExp =<< mapExpM transform e
  pure $ stms <> oneStm (Let pat aux e')
  where
    transform =
      identityMapper
        { mapOnBody = \scope -> localScope scope . transformBody
        }

transformExp :: Exp GPUMem -> ExpandM (Stms GPUMem, Exp GPUMem)
transformExp (Op (Inner (SegOp (SegMap lvl space ts kbody)))) = do
  (alloc_stms, (lvl', _, kbody')) <- transformScanRed lvl space [] kbody
  pure
    ( alloc_stms,
      Op $ Inner $ SegOp $ SegMap lvl' space ts kbody'
    )
transformExp (Op (Inner (SegOp (SegRed lvl space ts kbody reds)))) = do
  (alloc_stms, (lvl', lams, kbody')) <-
    transformScanRed lvl space (map segBinOpLambda reds) kbody
  let reds' = zipWith (\red lam -> red {segBinOpLambda = lam}) reds lams
  pure
    ( alloc_stms,
      Op $ Inner $ SegOp $ SegRed lvl' space ts kbody' reds'
    )
transformExp (Op (Inner (SegOp (SegScan lvl space ts kbody scans post_op)))) = do
  (alloc_stms, (lvl', lams', kbody')) <-
    transformScanRed lvl space (segPostOpLambda post_op : map segBinOpLambda scans) kbody
  let post_op_lam : lams = lams'
  let scans' = zipWith (\red lam -> red {segBinOpLambda = lam}) scans lams
  pure
    ( alloc_stms,
      Op $ Inner $ SegOp $ SegScan lvl' space ts kbody' scans' (post_op {segPostOpLambda = post_op_lam})
    )
transformExp (Op (Inner (SegOp (SegHist lvl space ts kbody ops)))) = do
  (alloc_stms, (lvl', lams', kbody')) <- transformScanRed lvl space lams kbody
  let ops' = zipWith onOp ops lams'
  pure
    ( alloc_stms,
      Op $ Inner $ SegOp $ SegHist lvl' space ts kbody' ops'
    )
  where
    lams = map histOp ops
    onOp op lam = op {histOp = lam}
transformExp (WithAcc inputs lam) = do
  lam' <- transformLambda lam
  (input_alloc_stms, inputs') <- mapAndUnzipM onInput inputs
  pure
    ( mconcat input_alloc_stms,
      WithAcc inputs' lam'
    )
  where
    onInput (shape, arrs, Nothing) =
      pure (mempty, (shape, arrs, Nothing))
    onInput (shape, arrs, Just (op_lam, nes)) = do
      bound_outside <- asks $ namesFromList . M.keys
      let -- XXX: fake a SegLevel, which we don't have here.  We will not
          -- use it for anything, as we will not allow nonuniform
          -- allocations inside the update function.
          lvl = SegThread SegNoVirt Nothing
          (op_lam', lam_allocs) =
            extractLambdaAllocations (lvl, [0], Nothing) bound_outside mempty op_lam
          variantAlloc (_, Var v, _) = v `notNameIn` bound_outside
          variantAlloc _ = False
          (variant_allocs, invariant_allocs) = M.partition variantAlloc lam_allocs

      case M.elems variant_allocs of
        (_, v, _) : _ ->
          throwError $
            "Cannot handle un-sliceable allocation size: "
              ++ prettyString v
              ++ "\nLikely cause: nonuniform nested operations inside accumulator update operator."
        [] ->
          pure ()

      let num_is = shapeRank shape
          is = map paramName $ take num_is $ lambdaParams op_lam
      (alloc_stms, alloc_offsets) <-
        genericExpandedInvariantAllocations
          (const $ const (map pe64 $ shapeDims shape, map le64 is))
          invariant_allocs

      scope <- askScope
      let scope' = scopeOf op_lam <> scope <> scopeOf alloc_stms
      either throwError pure <=< runOffsetM scope' $ do
        op_lam'' <- offsetMemoryInLambda alloc_offsets op_lam'
        pure (alloc_stms, (shape, arrs, Just (op_lam'', nes)))
transformExp e =
  pure (mempty, e)

ensureGridKnown :: SegLevel -> ExpandM (SegLevel, KernelGrid)
ensureGridKnown lvl =
  case lvl of
    SegThread _ (Just grid) -> pure (lvl, grid)
    SegBlock _ (Just grid) -> pure (lvl, grid)
    _ -> error $ "ensureGridKnown: bad lvl " <> show lvl

transformScanRed ::
  SegLevel ->
  SegSpace ->
  [Lambda GPUMem] ->
  KernelBody GPUMem ->
  ExpandM (Stms GPUMem, (SegLevel, [Lambda GPUMem], KernelBody GPUMem))
transformScanRed lvl space ops kbody = do
  bound_outside <- asks $ namesFromList . M.keys
  let user = (lvl, [le64 $ segFlat space], Nothing)
      (kbody', kbody_allocs) =
        extractKernelBodyAllocations user bound_outside bound_in_kernel kbody
      (ops', ops_allocs) =
        unzip $ map (extractLambdaAllocations user bound_outside mempty) ops
      variantAlloc (_, Var v, _) = v `notNameIn` bound_outside
      variantAlloc _ = False
      (variant_allocs, invariant_allocs) =
        M.partition variantAlloc $ kbody_allocs <> mconcat ops_allocs
      badVariant (_, Var v, _) = v `notNameIn` bound_in_kernel
      badVariant _ = False

  case find badVariant $ M.elems variant_allocs of
    Just v ->
      throwError $
        "Cannot handle un-sliceable allocation size: "
          ++ prettyString v
          ++ "\nLikely cause: nonuniform nested operations inside parallel constructs."
    Nothing ->
      pure ()

  case loopCarriedMem $ bodyStms kbody <> foldMap (bodyStms . lambdaBody) ops of
    v : _ ->
      throwError $
        "Cannot handle memory block "
          ++ prettyString v
          ++ " that is allocated in a loop body and used in the next iteration."
    [] ->
      pure ()

  case lvl of
    SegBlock {}
      | not $ null variant_allocs ->
          throwError "Cannot handle invariant allocations in SegBlock."
    _ ->
      pure ()

  if null variant_allocs && null invariant_allocs
    then pure (mempty, (lvl, ops, kbody))
    else do
      (lvl', grid) <- ensureGridKnown lvl
      allocsForBody variant_allocs invariant_allocs grid space kbody kbody' $
        \offsets alloc_stms kbody'' -> do
          ops'' <- forM ops' $ \op' ->
            localScope (scopeOf op') $ offsetMemoryInLambda offsets op'
          pure (alloc_stms, (lvl', ops'', kbody''))
  where
    bound_in_kernel =
      namesFromList (M.keys $ scopeOfSegSpace space)
        <> boundInKernelBody kbody

boundInKernelBody :: KernelBody GPUMem -> Names
boundInKernelBody = namesFromList . M.keys . scopeOf . bodyStms

addStmsToKernelBody :: Stms GPUMem -> KernelBody GPUMem -> KernelBody GPUMem
addStmsToKernelBody stms kbody =
  kbody {bodyStms = stms <> bodyStms kbody}

allocsForBody ::
  Extraction ->
  Extraction ->
  KernelGrid ->
  SegSpace ->
  KernelBody GPUMem ->
  KernelBody GPUMem ->
  (RebaseMap -> Stms GPUMem -> KernelBody GPUMem -> OffsetM b) ->
  ExpandM b
allocsForBody variant_allocs invariant_allocs grid space kbody kbody' m = do
  (alloc_offsets, alloc_stms) <-
    memoryRequirements
      grid
      space
      (bodyStms kbody)
      variant_allocs
      invariant_allocs

  -- We assume that any shared memory allocations can be inserted back
  -- into kbody'. This would not work if we had SegRed/SegScan
  -- operations that performed shared memory allocations. We don't
  -- currently, and if we would in the future, we would need to be
  -- more careful about summarising the allocations in
  -- transformScanRed.
  let (alloc_stms_dev, alloc_stms_shared) =
        Seq.partition (not . isSharedAlloc) alloc_stms

  scope <- askScope
  let scope' = scopeOfSegSpace space <> scope <> scopeOf alloc_stms
  either throwError pure <=< runOffsetM scope' $ do
    kbody'' <-
      addStmsToKernelBody alloc_stms_shared
        <$> offsetMemoryInKernelBody alloc_offsets kbody'
    m alloc_offsets alloc_stms_dev kbody''
  where
    isSharedAlloc (Let _ _ (Op (Alloc _ (Space "shared")))) = True
    isSharedAlloc _ = False

memoryRequirements ::
  KernelGrid ->
  SegSpace ->
  Stms GPUMem ->
  Extraction ->
  Extraction ->
  ExpandM (RebaseMap, Stms GPUMem)
memoryRequirements grid space kstms variant_allocs invariant_allocs = do
  (num_threads, num_threads_stms) <-
    runBuilder . letSubExp "num_threads" . BasicOp $
      BinOp
        (Mul Int64 OverflowUndef)
        (unCount $ gridNumBlocks grid)
        (unCount $ gridBlockSize grid)

  (invariant_alloc_stms, invariant_alloc_offsets) <-
    inScopeOf num_threads_stms $
      expandedInvariantAllocations
        num_threads
        (gridNumBlocks grid)
        (gridBlockSize grid)
        invariant_allocs

  (variant_alloc_stms, variant_alloc_offsets) <-
    inScopeOf num_threads_stms $
      expandedVariantAllocations
        num_threads
        space
        kstms
        variant_allocs

  pure
    ( invariant_alloc_offsets <> variant_alloc_offsets,
      num_threads_stms <> invariant_alloc_stms <> variant_alloc_stms
    )

type Exp64 = TPrimExp Int64 VName

-- | Identifying the spot where an allocation occurs in terms of its
-- level and unique thread ID. For a 'SegThreadInBlock' user, also the
-- size of its index space, if that is bound outside the kernel.
type User = (SegLevel, [Exp64], Maybe Exp64)

-- | Memory blocks bound in a loop body and carried into the next iteration.
-- Each allocation gets a single block, so such a loop would overwrite memory
-- that is still in use. Double buffering is supposed to remove these.
loopCarriedMem :: Stms GPUMem -> [VName]
loopCarriedMem = execWriter . onStms
  where
    onStms = mapM_ $ onExp . stmExp

    onExp e = do
      case e of
        Loop merge _ body ->
          tell
            [ v
            | (p, SubExpRes _ (Var v)) <- zip (map fst merge) (bodyResult body),
              MemMem space <- [paramDec p],
              notScalar space,
              v `nameIn` boundInBody body
            ]
        _ -> pure ()
      void $ mapExpM mapper e

    mapper =
      (identityMapper @GPUMem)
        { mapOnBody = \_ body -> body <$ onStms (bodyStms body),
          mapOnOp = onOp
        }

    onOp (Inner (SegOp op)) = Inner . SegOp <$> mapSegOpM segMapper op
    onOp op = pure op

    segMapper =
      identitySegOpMapper
        { mapOnSegBinOpLambda = onLambda,
          mapOnSegPostOpLambda = onLambda,
          mapOnSegOpBody = \kbody -> kbody <$ onStms (bodyStms kbody)
        }

    onLambda lam = lam <$ onStms (bodyStms (lambdaBody lam))

-- | A description of allocations that have been extracted, and how
-- much memory (and which space) is needed.
type Extraction = M.Map VName (User, SubExp, Space)

extractKernelBodyAllocations ::
  User ->
  Names ->
  Names ->
  KernelBody GPUMem ->
  ( KernelBody GPUMem,
    Extraction
  )
extractKernelBodyAllocations lvl bound_outside bound_kernel =
  extractGenericBodyAllocations lvl bound_outside bound_kernel bodyStms $
    \stms kbody -> kbody {bodyStms = stms}

extractBodyAllocations ::
  User ->
  Names ->
  Names ->
  Body GPUMem ->
  (Body GPUMem, Extraction)
extractBodyAllocations user bound_outside bound_kernel =
  extractGenericBodyAllocations user bound_outside bound_kernel bodyStms $
    \stms body -> body {bodyStms = stms}

extractLambdaAllocations ::
  User ->
  Names ->
  Names ->
  Lambda GPUMem ->
  (Lambda GPUMem, Extraction)
extractLambdaAllocations user bound_outside bound_kernel lam =
  (lam {lambdaBody = body'}, allocs)
  where
    (body', allocs) =
      extractBodyAllocations user bound_outside bound_kernel $
        lambdaBody lam

extractGenericBodyAllocations ::
  User ->
  Names ->
  Names ->
  (body -> Stms GPUMem) ->
  (Stms GPUMem -> body -> body) ->
  body ->
  ( body,
    Extraction
  )
extractGenericBodyAllocations user bound_outside bound_kernel get_stms set_stms body =
  let bound_kernel' = bound_kernel <> boundByStms (get_stms body)
      (stms, allocs) =
        runWriter . fmap catMaybes $
          mapM (extractStmAllocations user bound_outside bound_kernel') $
            stmsToList (get_stms body)
   in (set_stms (stmsFromList stms) body, allocs)

expandable :: User -> Space -> Bool
expandable (SegBlock {}, _, _) (Space "shared") = False
expandable _ ScalarSpace {} = False
expandable _ _ = True

notScalar :: Space -> Bool
notScalar ScalarSpace {} = False
notScalar _ = True

extractStmAllocations ::
  User ->
  Names ->
  Names ->
  Stm GPUMem ->
  Writer Extraction (Maybe (Stm GPUMem))
extractStmAllocations user bound_outside bound_kernel (Let (Pat [patElem]) _ (Op (Alloc size space)))
  | expandable user space && expandableSize size
      -- FIXME: the '&& notScalar space' part is a hack because we
      -- don't otherwise hoist the sizes out far enough, and we
      -- promise to be super-duper-careful about not having variant
      -- scalar allocations.
      || (boundInKernel size && notScalar space) = do
      tell $ M.singleton (patElemName patElem) (user, size, space)
      pure Nothing
  where
    expandableSize (Var v) = v `nameIn` bound_outside || v `nameIn` bound_kernel
    expandableSize Constant {} = True
    boundInKernel (Var v) = v `nameIn` bound_kernel
    boundInKernel Constant {} = False
extractStmAllocations user bound_outside bound_kernel stm = do
  e <- mapExpM (expMapper user) $ stmExp stm
  pure $ Just $ stm {stmExp = e}
  where
    expMapper user' =
      (identityMapper @GPUMem)
        { mapOnBody = const $ onBody user',
          mapOnOp = onOp user'
        }

    onBody user' body = do
      let (body', allocs) = extractBodyAllocations user' bound_outside bound_kernel body
      tell allocs
      pure body'

    onOp (_, user_ids, _) (Inner (SegOp op)) =
      Inner . SegOp <$> mapSegOpM (opMapper user'') op
      where
        dims = segSpaceDims $ segSpace op
        user'' =
          (segLevel op, user_ids ++ [le64 (segFlat (segSpace op))], extent)
        extent
          | SegThreadInBlock {} <- segLevel op,
            all boundOutside dims =
              Just $ product $ map pe64 dims
          | otherwise = Nothing
    onOp _ op = pure op

    boundOutside (Var v) = v `nameIn` bound_outside
    boundOutside Constant {} = True

    opMapper user' =
      identitySegOpMapper
        { mapOnSegBinOpLambda = onLambda user',
          mapOnSegPostOpLambda = onLambda user',
          mapOnSegOpBody = onKernelBody user'
        }

    onKernelBody user' body = do
      let (body', allocs) =
            extractKernelBodyAllocations user' bound_outside bound_kernel body
      tell allocs
      pure body'

    onLambda user' lam = do
      body <- onBody user' $ lambdaBody lam
      pure lam {lambdaBody = body}

genericExpandedInvariantAllocations ::
  (User -> Space -> ([Exp64], [Exp64])) -> Extraction -> ExpandM (Stms GPUMem, RebaseMap)
genericExpandedInvariantAllocations getNumUsers invariant_allocs = do
  -- We expand the invariant allocations by adding an inner dimension
  -- equal to the number of kernel threads.
  (rebases, alloc_stms) <- runBuilder $ mapM expand $ M.toList invariant_allocs

  pure (alloc_stms, mconcat rebases)
  where
    expand (mem, (user, per_thread_size, space)) = do
      let num_users = fst $ getNumUsers user space
          allocpat = Pat [PatElem mem $ MemMem space]
      total_size <-
        letExp "total_size" <=< toExp . product $
          pe64 per_thread_size : num_users
      letBind allocpat $ Op $ Alloc (Var total_size) space
      pure $ M.singleton mem $ newBase user space

    newBaseThread user space _old_shape =
      let (dims, user_ids) = getNumUsers user space
       in ( flattenIndex dims user_ids,
            product dims
          )

    newBase user@(SegThreadInBlock {}, _, _) space = newBaseThread user space
    newBase user@(SegThread {}, _, _) space = newBaseThread user space
    newBase user@(SegBlock {}, _, _) space = \_old_shape ->
      let (dims, user_ids) = getNumUsers user space
       in ( flattenIndex dims user_ids,
            product dims
          )

expandedInvariantAllocations ::
  SubExp ->
  Count NumBlocks SubExp ->
  Count BlockSize SubExp ->
  Extraction ->
  ExpandM (Stms GPUMem, RebaseMap)
expandedInvariantAllocations num_threads (Count num_tblocks) (Count tblock_size) =
  genericExpandedInvariantAllocations getNumUsers
  where
    getNumUsers (SegThread {}, [gtid], _) _ = ([pe64 num_threads], [gtid])
    getNumUsers (SegThread {}, [gid, ltid], _) _ =
      ([pe64 num_tblocks, pe64 tblock_size], [gid, ltid])
    getNumUsers (SegThreadInBlock {}, [gtid], _) _ = ([pe64 num_threads], [gtid])
    getNumUsers (SegThreadInBlock {}, [_gid, ltid], extent) (Space "shared") =
      ([inBlockUsers extent], [ltid])
    getNumUsers (SegThreadInBlock {}, [gid, ltid], extent) (Space "device") =
      ([pe64 num_tblocks, inBlockUsers extent], [gid, ltid])
    getNumUsers (SegBlock {}, [gid], _) _ = ([pe64 num_tblocks], [gid])
    getNumUsers user space = error $ "getNumUsers: unhandled " ++ show (user, space)

    -- The number of threads in a block that use an in-block allocation.
    inBlockUsers = maybe (pe64 tblock_size) (sMin64 (pe64 tblock_size))

expandedVariantAllocations ::
  SubExp ->
  SegSpace ->
  Stms GPUMem ->
  Extraction ->
  ExpandM (Stms GPUMem, RebaseMap)
expandedVariantAllocations _ _ _ variant_allocs
  | null variant_allocs = pure (mempty, mempty)
expandedVariantAllocations num_threads kspace kstms variant_allocs = do
  let sizes_to_blocks = removeCommonSizes variant_allocs
      variant_sizes = map fst sizes_to_blocks

  (slice_stms, offsets, size_sums) <-
    sliceKernelSizes num_threads variant_sizes kspace kstms
  -- Note the recursive call to expand allocations inside the newly
  -- produced kernels.
  slice_stms_tmp <- simplifyStms =<< explicitAllocationsInStms slice_stms
  slice_stms' <- transformStms slice_stms_tmp

  let variant_allocs' :: [(VName, (SubExp, SubExp, Space))]
      variant_allocs' =
        concat $
          zipWith memInfo (map snd sizes_to_blocks) (zip offsets size_sums)
      memInfo blocks (offset, total_size) =
        [(mem, (Var offset, Var total_size, space)) | (mem, space) <- blocks]

  -- We expand the invariant allocations by adding an inner dimension
  -- equal to the sum of the sizes required by different threads.
  (alloc_stms, rebases) <- mapAndUnzipM expand variant_allocs'

  pure (slice_stms' <> stmsFromList alloc_stms, mconcat rebases)
  where
    expand (mem, (_offset, total_size, space)) = do
      let allocpat = Pat [PatElem mem $ MemMem space]
      pure
        ( Let allocpat (defAux ()) $ Op $ Alloc total_size space,
          M.singleton mem newBase
        )

    num_threads' = pe64 num_threads
    gtid = le64 $ segFlat kspace

    -- For the variant allocations, we add an inner dimension,
    -- which is then offset by a thread-specific amount.
    newBase _old_shape =
      (gtid, num_threads')

type Expansion = (Exp64, Exp64)

-- | A map from memory block names to index function embeddings..
type RebaseMap = M.Map VName ([Exp64] -> Expansion)

--- Modifying the index functions of code.

newtype OffsetM a
  = OffsetM (BuilderT GPUMem (StateT VNameSource (Either String)) a)
  deriving
    ( Applicative,
      Functor,
      Monad,
      HasScope GPUMem,
      LocalScope GPUMem,
      MonadError String,
      MonadFreshNames
    )

instance MonadBuilder OffsetM where
  type Rep OffsetM = GPUMem
  mkExpDecM pat e = OffsetM $ mkExpDecM pat e
  mkBodyM stms res = OffsetM $ mkBodyM stms res
  mkLetNamesM pat e = OffsetM $ mkLetNamesM pat e

  addStms = OffsetM . addStms
  collectStms (OffsetM m) = OffsetM $ collectStms m

runOffsetM ::
  (MonadFreshNames m) =>
  Scope GPUMem ->
  OffsetM a ->
  m (Either String a)
runOffsetM scope (OffsetM m) = modifyNameSource $ \src ->
  case runStateT (runBuilderT m scope) src of
    Left e -> (Left e, src)
    Right (x, src') -> (Right (fst x), src')

lookupNewBase :: VName -> [Exp64] -> RebaseMap -> Maybe Expansion
lookupNewBase name x offsets =
  ($ x) <$> M.lookup name offsets

offsetMemoryInKernelBody :: RebaseMap -> KernelBody GPUMem -> OffsetM (KernelBody GPUMem)
offsetMemoryInKernelBody offsets kbody = do
  stms' <-
    collectStms_ $
      mapM_ (addStm <=< offsetMemoryInStm offsets) (bodyStms kbody)
  pure kbody {bodyStms = stms'}

offsetMemoryInBody :: RebaseMap -> Body GPUMem -> OffsetM (Body GPUMem)
offsetMemoryInBody offsets (Body _ stms res) = do
  buildBody_ $ do
    mapM_ (addStm <=< offsetMemoryInStm offsets) stms
    pure res

argsContext :: [SubExp] -> OffsetM [SubExp]
argsContext = fmap concat . mapM resCtx
  where
    resCtx se = do
      v_t <- subExpMemInfo se
      case v_t of
        MemArray _ _ _ (ArrayIn mem lmad) -> do
          ctxs <- mapM (letSubExp "ctx" <=< toExp) (LMAD.existentialized lmad)
          pure $ Var mem : ctxs
        _ -> pure []

offsetMemoryInBodyReturnCtx :: RebaseMap -> Body GPUMem -> OffsetM (Body GPUMem)
offsetMemoryInBodyReturnCtx offsets (Body _ stms res) = do
  buildBody_ $ do
    mapM_ (addStm <=< offsetMemoryInStm offsets) stms
    ctx <- argsContext $ map resSubExp res
    pure $ res <> subExpsRes ctx

lmadFrom :: LMAD.Shape num -> [num] -> LMAD.LMAD num
lmadFrom shape xs =
  LMAD.LMAD (head xs) $ zipWith LMAD.LMADDim (drop 1 xs) shape

-- | Append pattern elements corresponding to memory and index
-- function components for every array bound in the pattern.
addPatternContext :: Pat LetDecMem -> OffsetM (Pat LetDecMem)
addPatternContext (Pat pes) = localScope (scopeOfPat (Pat pes)) $ do
  (pes_ctx, pes') <- mapAccumLM onType [] pes
  pure $ Pat $ pes' <> pes_ctx
  where
    onType
      acc
      (PatElem pe_v (MemArray pt pe_shape pe_u (ArrayIn pe_mem lmad))) = do
        space <- lookupMemSpace pe_mem
        pe_mem' <- newVName $ baseName pe_mem <> "_ext"
        let num_exts = length (LMAD.existentialized lmad)
        lmad_exts <-
          replicateM num_exts $
            PatElem <$> newVName "ext" <*> pure (MemPrim int64)
        let pe_lmad' = lmadFrom (LMAD.shape lmad) $ map (le64 . patElemName) lmad_exts
        pure
          ( acc ++ PatElem pe_mem' (MemMem space) : lmad_exts,
            PatElem pe_v $ MemArray pt pe_shape pe_u $ ArrayIn pe_mem' pe_lmad'
          )
    onType acc t = pure (acc, t)

-- | Append pattern elements corresponding to memory and index
-- function components for every array bound in the parameters.
addParamsContext :: [Param FParamMem] -> OffsetM [Param FParamMem]
addParamsContext ps = localScope (scopeOfFParams ps) $ do
  (ps_ctx, ps') <- mapAccumLM onType [] ps
  pure $ ps' <> ps_ctx
  where
    onType acc (Param attr v (MemArray pt shape o (ArrayIn mem lmad))) = do
      space <- lookupMemSpace mem
      mem' <- newVName $ baseName mem <> "_ext"
      let num_exts = length (LMAD.existentialized lmad)
      lmad_exts <-
        replicateM num_exts $
          Param mempty <$> newVName "ext" <*> pure (MemPrim int64)
      let lmad' = lmadFrom (LMAD.shape lmad) $ map (le64 . paramName) lmad_exts
      pure
        ( acc ++ Param mempty mem' (MemMem space) : lmad_exts,
          Param attr v $ MemArray pt shape o $ ArrayIn mem' lmad'
        )
    onType acc t = pure (acc, t)

offsetBranch ::
  Pat LetDecMem ->
  [BranchTypeMem] ->
  OffsetM (Pat LetDecMem, [BranchTypeMem])
offsetBranch (Pat pes) ts = do
  ((pes_ctx, ts_ctx), (pes', ts')) <-
    bimap unzip unzip <$> mapAccumLM onType [] (zip pes ts)
  pure (Pat $ pes' <> pes_ctx, ts' <> ts_ctx)
  where
    onType
      acc
      ( PatElem pe_v (MemArray _ pe_shape pe_u (ArrayIn pe_mem pe_lmad)),
        MemArray pt shape o meminfo
        ) = do
        (space, lmad) <- case meminfo of
          ReturnsInBlock mem lmad -> do
            space <- lookupMemSpace mem
            pure (space, lmad)
          ReturnsNewBlock space _ lmad ->
            pure (space, lmad)
        pe_mem' <- newVName $ baseName pe_mem <> "_ext"
        let start = length ts + length acc
            num_exts = length (LMAD.existentialized lmad)
            ext (Free se) = Free <$> pe64 se
            ext (Ext i) = le64 (Ext i)
        lmad_exts <-
          replicateM num_exts $
            PatElem <$> newVName "ext" <*> pure (MemPrim int64)
        let pe_lmad' = lmadFrom (LMAD.shape pe_lmad) $ map (le64 . patElemName) lmad_exts
        pure
          ( acc
              ++ (PatElem pe_mem' $ MemMem space, MemMem space)
              : map (,MemPrim int64) lmad_exts,
            ( PatElem pe_v $ MemArray pt pe_shape pe_u $ ArrayIn pe_mem' pe_lmad',
              MemArray pt shape o . ReturnsNewBlock space start . fmap ext $
                LMAD.mkExistential (shapeDims shape) (1 + start)
            )
          )
    onType acc t = pure (acc, t)

offsetMemoryInPat :: RebaseMap -> Pat LetDecMem -> [ExpReturns] -> Pat LetDecMem
offsetMemoryInPat offsets (Pat pes) rets = do
  Pat $ zipWith onPE pes rets
  where
    onPE
      (PatElem name (MemArray pt shape o (ArrayIn mem _)))
      (MemArray _ _ _ info)
        | Just lmad <- getLMAD info =
            PatElem name . MemArray pt shape o . ArrayIn mem $
              fmap (fmap unExt) lmad
    onPE pe _ =
      offsetMemoryInMemBound offsets <$> pe
    unExt (Ext i) = patElemName (pes !! i)
    unExt (Free v) = v
    getLMAD (Just (ReturnsNewBlock _ _ lmad)) = Just lmad
    getLMAD (Just (ReturnsInBlock _ lmad)) = Just lmad
    getLMAD _ = Nothing

offsetMemoryInParam :: RebaseMap -> Param (MemBound o) -> Param (MemBound o)
offsetMemoryInParam offsets = fmap $ offsetMemoryInMemBound offsets

offsetMemoryInMemBound :: RebaseMap -> MemBound o -> MemBound o
offsetMemoryInMemBound offsets (MemArray pt shape o (ArrayIn mem lmad))
  | Just (base, p) <- lookupNewBase mem (LMAD.shape lmad) offsets =
      MemArray pt shape o $ ArrayIn mem $ LMAD.expand base p lmad
offsetMemoryInMemBound _ info = info

offsetMemoryInBodyReturns :: RebaseMap -> BodyReturns -> BodyReturns
offsetMemoryInBodyReturns offsets (MemArray pt shape o (ReturnsInBlock mem lmad))
  | Just lmad' <- isStaticLMAD lmad,
    Just (base, p) <- lookupNewBase mem (LMAD.shape lmad') offsets =
      MemArray pt shape o $
        ReturnsInBlock mem $
          LMAD.expand (Free <$> base) (fmap Free p) lmad
offsetMemoryInBodyReturns _ br = br

offsetMemoryInLambda :: RebaseMap -> Lambda GPUMem -> OffsetM (Lambda GPUMem)
offsetMemoryInLambda offsets lam = do
  let lam' = lam {lambdaParams = map (offsetMemoryInParam offsets) (lambdaParams lam)}
  body <- inScopeOf lam' $ offsetMemoryInBody offsets $ lambdaBody lam'
  pure $ lam' {lambdaBody = body}

-- A loop may have memory parameters, and those memory blocks may
-- be expanded.  We assume (but do not check - FIXME) that if the
-- initial value of a loop parameter is an expanded memory block,
-- then so will the result be.
offsetMemoryInLoopParams ::
  RebaseMap ->
  [(FParam GPUMem, SubExp)] ->
  (RebaseMap -> [(FParam GPUMem, SubExp)] -> OffsetM a) ->
  OffsetM a
offsetMemoryInLoopParams offsets merge f = do
  let (params, args) = unzip merge
  params' <- addParamsContext params
  args' <- (args <>) <$> argsContext args
  f offsets' $ zip params' args'
  where
    offsets' = extend offsets
    extend rm = foldl' onParamArg rm merge
    onParamArg rm (param, Var arg)
      | Just x <- M.lookup arg rm =
          M.insert (paramName param) x rm
    onParamArg rm _ = rm

-- | Handles only the expressions where we do not change the number of
-- results; meaning anything except Loop, Match, and nonscalar Apply.
offsetMemoryInExp :: RebaseMap -> Exp GPUMem -> OffsetM (Exp GPUMem)
offsetMemoryInExp offsets = mapExpM recurse
  where
    recurse =
      (identityMapper @GPUMem)
        { mapOnBody = \bscope -> localScope bscope . offsetMemoryInBody offsets,
          mapOnBranchType = pure . offsetMemoryInBodyReturns offsets,
          mapOnOp = onOp
        }
    onOp (Inner (SegOp op)) =
      Inner . SegOp
        <$> localScope (scopeOfSegSpace (segSpace op)) (mapSegOpM segOpMapper op)
      where
        segOpMapper =
          identitySegOpMapper
            { mapOnSegOpBody = offsetMemoryInKernelBody offsets,
              mapOnSegBinOpLambda = offsetMemoryInLambda offsets,
              mapOnSegPostOpLambda = offsetMemoryInLambda offsets
            }
    onOp op = pure op

offsetMemoryInStm :: RebaseMap -> Stm GPUMem -> OffsetM (Stm GPUMem)
offsetMemoryInStm offsets (Let pat dec (Match cond cases defbody (MatchDec ts kind))) = do
  cases' <- forM cases $ \(Case vs body) ->
    Case vs <$> offsetMemoryInBodyReturnCtx offsets body
  defbody' <- offsetMemoryInBodyReturnCtx offsets defbody
  (pat', ts') <- offsetBranch pat ts
  pure $ Let pat' dec $ Match cond cases' defbody' $ MatchDec ts' kind
offsetMemoryInStm offsets (Let pat dec (Loop merge form body)) = do
  loop' <-
    offsetMemoryInLoopParams offsets merge $ \offsets' merge' -> do
      body' <-
        localScope
          (scopeOfFParams (map fst merge') <> scopeOfLoopForm form)
          (offsetMemoryInBodyReturnCtx offsets' body)
      pure $ Loop merge' form body'
  pat' <- addPatternContext pat
  pure $ Let pat' dec loop'
offsetMemoryInStm offsets (Let pat dec e) = do
  e' <- offsetMemoryInExp offsets e
  pat' <-
    offsetMemoryInPat offsets pat
      <$> ( maybe (throwError "offsetMemoryInStm: ill-typed") pure
              =<< expReturns e'
          )
  scope <- askScope
  -- Try to recompute the index function.  Fall back to creating rebase
  -- operations with the RebaseMap.
  rts <-
    maybe (throwError "offsetMemoryInStm: ill-typed") pure $
      runReader (expReturns e') scope
  let pat'' = Pat $ zipWith pick (patElems pat') rts
  pure $ Let pat'' dec e'
  where
    pick
      (PatElem name (MemArray pt s o _ret))
      (MemArray _ _ _ (Just (ReturnsInBlock m extlmad)))
        | Just lmad <- instantiateLMAD extlmad =
            PatElem name (MemArray pt s o (ArrayIn m lmad))
    pick p _ = p

    instantiateLMAD :: ExtLMAD -> Maybe LMAD
    instantiateLMAD = traverse (traverse inst)
      where
        inst Ext {} = Nothing
        inst (Free x) = pure x

---- Slicing allocation sizes out of a kernel.

unAllocGPUStms :: Stms GPUMem -> Either String (Stms GPU.GPU)
unAllocGPUStms = unAllocStms False
  where
    unAllocBody (Body dec stms res) =
      Body dec <$> unAllocStms True stms <*> pure res

    unAllocKernelBody (Body dec stms res) =
      Body dec <$> unAllocStms True stms <*> pure res

    unAllocStms nested = mapM (unAllocStm nested)

    unAllocStm nested stm@(Let pat dec (Op Alloc {}))
      | nested =
          throwError $ "Cannot handle nested allocation: " <> prettyString stm
      | otherwise =
          Let
            <$> unAllocPat pat
            <*> pure dec
            <*> pure (BasicOp (SubExp $ Constant UnitValue))
    unAllocStm _ (Let pat dec e) =
      Let <$> unAllocPat pat <*> pure dec <*> mapExpM unAlloc' e

    unAllocLambda (Lambda params ret body) =
      Lambda (map unParam params) ret <$> unAllocBody body

    unAllocPat (Pat pes) =
      Pat <$> mapM (rephrasePatElem (Right . unMem)) pes

    unAllocOp Alloc {} = Left "unAllocOp: unhandled Alloc"
    unAllocOp EnsureDirect {} = Left "unAllocOp: unhandled EnsureDirect"
    unAllocOp (Inner OtherOp {}) = Left "unAllocOp: unhandled OtherOp"
    unAllocOp (Inner GPUBody {}) = Left "unAllocOp: unhandled GPUBody"
    unAllocOp (Inner (SizeOp op)) = pure $ SizeOp op
    unAllocOp (Inner (SegOp op)) = SegOp <$> mapSegOpM mapper op
      where
        mapper =
          identitySegOpMapper
            { mapOnSegBinOpLambda = unAllocLambda,
              mapOnSegPostOpLambda = unAllocLambda,
              mapOnSegOpBody = unAllocKernelBody
            }

    unParam = fmap unMem

    unT = Right . unMem

    unAlloc' =
      Mapper
        { mapOnBody = const unAllocBody,
          mapOnRetType = unT,
          mapOnBranchType = unT,
          mapOnFParam = Right . unParam,
          mapOnLParam = Right . unParam,
          mapOnOp = unAllocOp,
          mapOnSubExp = Right,
          mapOnVName = Right
        }

unMem :: MemInfo d o ret -> TypeBase (ShapeBase d) o
unMem (MemPrim pt) = Prim pt
unMem (MemArray pt shape o _) = Array pt shape o
unMem (MemAcc acc ispace ts) = Acc acc ispace ts
unMem MemMem {} = Prim Unit

unAllocScope :: Scope GPUMem -> Scope GPU.GPU
unAllocScope = M.map unInfo
  where
    unInfo (LetName dec) = LetName $ unMem dec
    unInfo (FParamName dec) = FParamName $ unMem dec
    unInfo (LParamName dec) = LParamName $ unMem dec
    unInfo (IndexName it) = IndexName it

removeCommonSizes :: Extraction -> [(SubExp, [(VName, Space)])]
removeCommonSizes = M.toList . foldl' comb mempty . M.toList
  where
    comb m (mem, (_, size, space)) = M.insertWith (++) size [(mem, space)] m

copyConsumed :: (MonadBuilder m, AliasableRep (Rep m)) => Stms (Rep m) -> m (Stms (Rep m))
copyConsumed stms = do
  let consumed = namesToList $ snd $ snd $ Alias.analyseStms mempty stms
  collectStms_ $ do
    consumed' <- mapM copy consumed
    let substs = M.fromList (zip consumed consumed')
    addStms $ substituteNames substs stms
  where
    copy v = letExp (baseName v <> "_copy") $ BasicOp $ Replicate mempty $ Var v

data KernelInput = KernelInput
  { kernelInputName :: VName,
    kernelInputType :: Type,
    kernelInputArray :: VName,
    kernelInputIndices :: [SubExp]
  }
  deriving (Show)

readKernelInput :: (MonadBuilder m, Rep m ~ GPU.GPU) => KernelInput -> m ()
readKernelInput inp = do
  let pe = PatElem (kernelInputName inp) $ kernelInputType inp
  letBind (Pat [pe]) . BasicOp $
    case kernelInputType inp of
      Acc {} ->
        SubExp $ Var $ kernelInputArray inp
      _ ->
        Index (kernelInputArray inp) . Slice $
          map DimFix (kernelInputIndices inp)
            ++ map sliceDim (arrayDims (kernelInputType inp))

prepareRedOrScan ::
  (MonadBuilder m, Rep m ~ GPU.GPU) =>
  Certs ->
  SubExp ->
  Lambda GPU.GPU ->
  [VName] ->
  [(VName, SubExp)] ->
  [KernelInput] ->
  m (SegSpace, KernelBody GPU.GPU)
prepareRedOrScan cs w map_lam arrs ispace inps = do
  gtid <- newVName "gtid"
  space <- mkSegSpace $ ispace ++ [(gtid, w)]
  kbody <- fmap (uncurry (flip (Body ()))) $
    runBuilder $
      localScope (scopeOfSegSpace space) $ do
        mapM_ readKernelInput inps
        certifying cs . mapM_ readKernelInput $ do
          (p, arr) <- zip (lambdaParams map_lam) arrs
          pure $ KernelInput (paramName p) (paramType p) arr [Var gtid]
        res <- bodyBind (lambdaBody map_lam)
        forM res $ \(SubExpRes res_cs se) -> pure $ Returns ResultMaySimplify res_cs se

  pure (space, kbody)

segRed ::
  (MonadBuilder m, Rep m ~ GPU.GPU) =>
  SegOpLevel (Rep m) ->
  Pat (LetDec (Rep m)) ->
  Certs ->
  SubExp -> -- segment size
  [SegBinOp (Rep m)] ->
  Lambda (Rep m) ->
  [VName] ->
  [(VName, SubExp)] -> -- ispace = pair of (gtid, size) for the maps on "top" of this reduction
  [KernelInput] -> -- inps = inputs that can be looked up by using the gtids from ispace
  m (Stms (Rep m))
segRed lvl pat cs w ops map_lam arrs ispace inps = runBuilder_ $ do
  (kspace, kbody) <- prepareRedOrScan cs w map_lam arrs ispace inps
  letBind pat . Op . segOp $
    SegRed lvl kspace (lambdaReturnType map_lam) kbody ops

dummyDim ::
  (MonadBuilder m) =>
  Pat Type ->
  m (Pat Type, [(VName, SubExp)], m ())
dummyDim pat = do
  -- We add a unit-size segment on top to ensure that the result
  -- of the SegRed is an array, which we then immediately index.
  -- This is useful in the case that the value is used on the
  -- device afterwards, as this may save an expensive
  -- host-device copy (scalars are kept on the host, but arrays
  -- may be on the device).
  let addDummyDim t = t `arrayOfRow` intConst Int64 1
  pat' <- fmap addDummyDim <$> renamePat pat
  dummy <- newVName "dummy"
  let ispace = [(dummy, intConst Int64 1)]

  pure
    ( pat',
      ispace,
      forM_ (zip (patNames pat') (patNames pat)) $ \(from, to) -> do
        from_t <- lookupType from
        letBindNames [to] . BasicOp $
          case from_t of
            Acc {} -> SubExp $ Var from
            _ -> Index from $ fullSlice from_t [DimFix $ intConst Int64 0]
    )

nonSegRed ::
  (MonadBuilder m, Rep m ~ GPU.GPU) =>
  SegOpLevel (Rep m) ->
  Pat Type ->
  SubExp ->
  [SegBinOp (Rep m)] ->
  Lambda (Rep m) ->
  [VName] ->
  m (Stms (Rep m))
nonSegRed lvl pat w ops map_lam arrs = runBuilder_ $ do
  (pat', ispace, read_dummy) <- dummyDim pat
  addStms =<< segRed lvl pat' mempty w ops map_lam arrs ispace []
  read_dummy

-- Important for edge cases (#1838) that the Stms here still have the
-- Allocs we are actually trying to get rid of.
sliceKernelSizes ::
  SubExp ->
  [SubExp] ->
  SegSpace ->
  Stms GPUMem ->
  ExpandM (Stms GPU.GPU, [VName], [VName])
sliceKernelSizes num_threads sizes space kstms = do
  kstms' <- either throwError pure $ unAllocGPUStms kstms
  let num_sizes = length sizes
      i64s = replicate num_sizes $ Prim int64

  kernels_scope <- asks unAllocScope

  (max_lam, _) <- flip runBuilderT kernels_scope $ do
    xs <- replicateM num_sizes $ newParam "x" (Prim int64)
    ys <- replicateM num_sizes $ newParam "y" (Prim int64)
    (zs, stms) <- localScope (scopeOfLParams $ xs ++ ys) $
      collectStms $
        forM (zip xs ys) $ \(x, y) ->
          fmap subExpRes . letSubExp "z" . BasicOp $
            BinOp (SMax Int64) (Var $ paramName x) (Var $ paramName y)
    pure $ Lambda (xs ++ ys) i64s (mkBody stms zs)

  flat_gtid_lparam <- newParam "flat_gtid" (Prim (IntType Int64))

  size_lam' <- localScope (scopeOfSegSpace space) . fmap fst . flip runBuilderT kernels_scope $
    GPU.simplifyLambda <=< mkLambda [flat_gtid_lparam] $ do
      -- Even though this SegRed is one-dimensional, we need to
      -- provide indexes corresponding to the original potentially
      -- multi-dimensional construct.
      let (kspace_gtids, kspace_dims) = unzip $ unSegSpace space
          new_inds =
            unflattenIndex
              (map pe64 kspace_dims)
              (pe64 $ Var $ paramName flat_gtid_lparam)
      zipWithM_ letBindNames (map pure kspace_gtids) =<< mapM toExp new_inds
      mapM_ addStm =<< copyConsumed kstms'
      pure $ subExpsRes sizes

  ((maxes_per_thread, size_sums), slice_stms) <- flip runBuilderT kernels_scope $ do
    pat <-
      basicPat <$> replicateM num_sizes (newIdent "max_per_thread" $ Prim int64)

    w <-
      letSubExp "size_slice_w"
        =<< foldBinOp (Mul Int64 OverflowUndef) (intConst Int64 1) (segSpaceDims space)

    thread_space_iota <-
      letExp "thread_space_iota" $
        BasicOp $
          Iota w (intConst Int64 0) (intConst Int64 1) Int64
    let red_op =
          SegBinOp
            Commutative
            max_lam
            (replicate num_sizes $ intConst Int64 0)
            mempty

    grid <- mkVirtGrid

    addStms
      =<< mapM renameStm
      =<< nonSegRed (SegThread SegVirt (Just grid)) pat w [red_op] size_lam' [thread_space_iota]

    size_sums <- forM (patNames pat) $ \threads_max ->
      letExp "size_sum" $
        BasicOp $
          BinOp (Mul Int64 OverflowUndef) (Var threads_max) num_threads

    pure (patNames pat, size_sums)

  pure (slice_stms, maxes_per_thread, size_sums)
