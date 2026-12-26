{-# LANGUAGE TypeFamilies #-}

module Futhark.Analysis.MemAlias
  ( analyzeSeqMem,
    analyzeGPUMem,
    analyzeMCMem,
    aliasesOf,
    mayAlias,
    symmetric,
    MemAliases,
  )
where

import Control.Monad
import Control.Monad.Reader
import Data.Bifunctor
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map qualified as M
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.Set qualified as S
import Futhark.IR.GPUMem as GPU
import Futhark.IR.MCMem as MC
import Futhark.IR.SeqMem
import Futhark.Util
import Futhark.Util.Pretty

-- | Maps the name of a memory block to the names of memory blocks that it may
-- be. Memory bound by a branch, a loop or a function call may be any memory
-- that is passed to or returned from it. Records only the aliases of memory
-- blocks, however we can compute "memory aliases" of arrays by seeing whether
-- the memory blocks are aliased according to this relation. This is useful as
-- e.g. double buffering may put two arrays that are not aliased in the usual
-- sense into the same memory block.
--
-- The aliasing relation is transitive, but not symmetric. Consider for instance
-- the following:
--
-- @
--   let xs@mem_1 =
--     if ... then
--       replicate i 0 @ mem_2
--     else
--       replicate j 1 @ mem_3
-- @
--
-- Here, @mem_1@ may be @mem_2@ or @mem_3@, but @mem_2@ and @mem_3@ are
-- distinct. The 'symmetric' closure relates @mem_2@ and @mem_3@ to @mem_1@ as
-- well.
newtype MemAliases = MemAliases (M.Map VName Names)
  deriving (Show, Eq)

instance Semigroup MemAliases where
  (MemAliases m1) <> (MemAliases m2) = MemAliases $ M.unionWith (<>) m1 m2

instance Monoid MemAliases where
  mempty = MemAliases mempty

instance Pretty MemAliases where
  pretty (MemAliases m) = stack $ map f $ M.toList m
    where
      f (v, vs) = pretty v <+> "aliases:" </> indent 2 (oneLine $ pretty vs)

addAlias :: VName -> VName -> MemAliases -> MemAliases
addAlias v1 v2 m =
  m <> singleton v1 (oneName v2) <> singleton v2 mempty

singleton :: VName -> Names -> MemAliases
singleton v ns = MemAliases $ M.singleton v ns

-- | The memory blocks that this memory is related to, not including itself.
aliasesOf :: MemAliases -> VName -> Names
aliasesOf (MemAliases m) v = fromMaybe mempty $ M.lookup v m

-- | May any of these memory blocks be any of those?  Only meaningful for the
-- relation produced by the analysis, not for its 'symmetric' closure.
mayAlias :: MemAliases -> Names -> Names -> Bool
mayAlias m xs ys = referents xs `namesIntersect` referents ys
  where
    referents vs = vs <> foldMap (aliasesOf m) (namesToList vs)

isIn :: VName -> MemAliases -> Bool
isIn v (MemAliases m) = v `S.member` M.keysSet m

newtype Env inner = Env {onInner :: MemAliases -> inner -> MemAliasesM inner MemAliases}

type MemAliasesM inner a = Reader (Env inner) a

analyzeSegOp ::
  (Mem rep inner, LetDec rep ~ LetDecMem) =>
  MemAliases ->
  SegOp lvl rep ->
  MemAliasesM (inner rep) MemAliases
analyzeSegOp m = flip analyzeStms m . bodyStms . segBody

analyzeHostOp :: MemAliases -> HostOp NoOp GPUMem -> MemAliasesM (HostOp NoOp GPUMem) MemAliases
analyzeHostOp m (SegOp op) = analyzeSegOp m op
analyzeHostOp m SizeOp {} = pure m
analyzeHostOp m (GPUBody _ body) = analyzeStms (bodyStms body) m
analyzeHostOp m (GPU.OtherOp NoOp) = pure m

analyzeMCOp :: MemAliases -> MCOp NoOp MCMem -> MemAliasesM (MCOp NoOp MCMem) MemAliases
analyzeMCOp m (ParOp par_op op) = foldM analyzeSegOp m $ maybeToList par_op <> [op]
analyzeMCOp m (MC.OtherOp NoOp) = pure m

analyzeStm ::
  (Mem rep inner, LetDec rep ~ LetDecMem) =>
  MemAliases ->
  Stm rep ->
  MemAliasesM (inner rep) MemAliases
analyzeStm m (Let (Pat [PatElem vname _]) _ (Op (Alloc _ _))) =
  pure $ m <> singleton vname mempty
analyzeStm m (Let (Pat (PatElem mem_name _ : _)) _ (Op (EnsureDirect _))) =
  pure $ m <> singleton mem_name mempty
analyzeStm m (Let _ _ (Op (EnsureDirect _))) = pure m
analyzeStm m (Let _ _ (Op (Inner inner))) = do
  on_inner <- asks onInner
  on_inner m inner
analyzeStm m (Let pat _ (Match _ cases defbody _)) = do
  let bodies = defbody : map caseBody cases
  m' <- foldM (flip analyzeStms) m $ map bodyStms bodies
  foldMap (zip (patNames pat) . map resSubExp . bodyResult) bodies
    & mapMaybe (filterFun m')
    & foldr (uncurry addAlias) m'
    & pure
analyzeStm m (Let pat _ (Loop params _ body)) = do
  let m_init =
        map snd params
          & zip (patNames pat)
          & mapMaybe (filterFun m)
          & foldr (uncurry addAlias) m
      m_params =
        mapMaybe (filterFun m_init . first paramName) params
          & foldr (uncurry addAlias) m_init
  m_body <- analyzeStms (bodyStms body) m_params
  -- The pattern aliases the results, and so does each parameter, because the
  -- result is its value in the next iteration.
  let res = map resSubExp $ bodyResult body
  zip (patNames pat <> map (paramName . fst) params) (res <> res)
    & mapMaybe (filterFun m_body)
    & foldr (uncurry addAlias) m_body
    & pure
analyzeStm m (Let pat _ e) =
  -- Memory bound by anything else, such as a function call, may be any memory
  -- that is passed to it.
  pure $ m <> foldMap bind (patElems pat)
  where
    bind (PatElem v (MemMem _)) =
      singleton v $ namesFromList $ filter (`isIn` m) $ namesToList $ freeIn e
    bind _ = mempty

filterFun :: MemAliases -> (VName, SubExp) -> Maybe (VName, VName)
filterFun m' (v, Var v') | v' `isIn` m' = Just (v, v')
filterFun _ _ = Nothing

analyzeStms ::
  (Mem rep inner, LetDec rep ~ LetDecMem) =>
  Stms rep ->
  MemAliases ->
  MemAliasesM (inner rep) MemAliases
analyzeStms =
  flip $ foldM analyzeStm

analyzeFun ::
  (Mem rep inner, LetDec rep ~ LetDecMem) =>
  FunDef rep ->
  MemAliasesM (inner rep) (Name, MemAliases)
analyzeFun f =
  funDefParams f
    & mapMaybe justMem
    & mconcat
    & analyzeStms (bodyStms $ funDefBody f)
    <&> (funDefName f,)
  where
    justMem (Param _ v (MemMem _)) = Just $ singleton v mempty
    justMem _ = Nothing

transitiveClosure :: MemAliases -> MemAliases
transitiveClosure ma@(MemAliases m) =
  M.foldMapWithKey
    ( \k ns ->
        namesToList ns
          & foldMap (aliasesOf ma)
          & singleton k
    )
    m
    <> ma

-- | Produce aliases for constants and for each function.
analyzeSeqMem :: Prog SeqMem -> (MemAliases, M.Map Name MemAliases)
analyzeSeqMem prog = runReader (analyze prog) $ Env $ \x _ -> pure x

-- | Produce aliases for constants and for each function.
analyzeGPUMem :: Prog GPUMem -> (MemAliases, M.Map Name MemAliases)
analyzeGPUMem prog = runReader (analyze prog) $ Env analyzeHostOp

-- | Produce aliases for constants and for each function.
analyzeMCMem :: Prog MCMem -> (MemAliases, M.Map Name MemAliases)
analyzeMCMem prog = runReader (analyze prog) $ Env analyzeMCOp

analyze ::
  (Mem rep inner, LetDec rep ~ LetDecMem) =>
  Prog rep ->
  MemAliasesM (inner rep) (MemAliases, M.Map Name MemAliases)
analyze prog =
  (,)
    <$> (progConsts prog & flip analyzeStms mempty <&> fixPoint transitiveClosure)
    <*> (progFuns prog & mapM analyzeFun <&> M.fromList <&> M.map (fixPoint transitiveClosure))

-- | Make the 'MemAliases' relation symmetric by making every alias relationship
-- bidirectional.
symmetric :: MemAliases -> MemAliases
symmetric ma@(MemAliases m) =
  M.foldMapWithKey (\k ns -> foldMap (`singleton` oneName k) (namesToList ns)) m <> ma
