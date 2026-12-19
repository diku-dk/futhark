{-# LANGUAGE Strict #-}

-- | This module contains the definition of the Scalar Environment,
--     i.e., used by analysis to expand scalar expressions, for
--     tracking iotas, etc.
module Futhark.AD.SpJac.DepIR
  ( SubDom(..),
    DomRange(..),
    ScalInd(..),
    SymMRefs(..),
    GenPred(..),
    SpecProp(..),
    SymPred(..),
    DimMemRef(..),
    IxfDep(..),
    DepSummary(..),
    FinDeps(..),
    DepTab,
    applyUnOp2Scal,
    applyBinOp2Scal
  )
  where

--import Control.Monad(foldM)
import Control.Monad (filterM, foldM)
import Data.Set qualified as S
--import Data.List qualified as L
import Data.Map.Strict qualified as M
import Futhark.IR.SOACS hiding (SOAC (..))
--import Language.Futhark.Syntax(VName)
--import Futhark.Tools
import Futhark.SoP.SoP
import Futhark.SoP.FourierMotzkin qualified as FM
import Futhark.SoP.ComplexSym.Symbol qualified as Sym
--import Futhark.AD.SpJac.SpJacM
import Futhark.IR.Mem.LMAD as Lmad
import Futhark.AD.SpJac.SpJacM

---------------------------------
--- intra-IR data-structures  ---
--- recorded in symbol tables ---
---------------------------------

data DomRange = DomRange
  { domLower :: SoP Sym.Symbol,
    domUpper :: SoP Sym.Symbol
  }
  deriving (Eq, Ord, Show)

-- | Pairs up an induction variable with its range.
--   When describing the global iteration space we
--   expect that the lower bound is 0, since loops
--   and maps are normalized recurrences. However,
--   for domain specialization, the lower bound may
--   be different than zero.
type IterDom = M.Map VName DomRange

-- | @SubDom@ denotes a sub-domain of the iteration space
--    corresponding to a specialization, e.g., by refining
--    the domain by means of if conditions. The specialized
--    domain represents only the refinement to the global
--    iteration-space domain, i.e., the unmodified iterators
--    are not represented.
--   @Other@ denotes whatever is left outside the sequence
--    of specializations.
data SubDom = SubDom IterDom | Other

-- | A representation of the value of a scalar variable
--   (assumed to be eventually used for indexing into an array).
--   1. @JustSoP@ represents it by an SoP.
--   2. @DisjSoP@ assumes a non-empty list and implements a
--        disjoint-and-covering partitioning of the global iteration
--        space, where said property needs to be enforced by the
--        implementation. (Each subdomain has its own SoP. 
--        The @IterDom@ contains only the necessary refinement to
--        the globasl iteration space, i.e., the unmodified iterators
--        are not represented.
--   Intended to replace @SoP Symbol@ in the @scalars@ field
--   of the @ScalEnv@ symbol table.
data ScalInd = JustSoP (SoP Sym.Symbol) | DisjSoP [(IterDom, SoP Sym.Symbol)]

-- | @SymMRefs@ denotes a symbolic, potentially non-afine set
--              of memory references:
--   1. @Leaf@ is a linear-memory-access descriptor (@LMAD@).
--        We will denote an Lmad by: @L = off + \bar{(n_i,s_i)}^{q}@
--        to denote the set of points @off + i_1*s_1 + ... + i_q*s_q@
--        where @0 <= i_k < n_k@ for all @k = 1 .. q@.
--   2. @FinU@ is a finete union of @SymMRefs@
--   3. @RecU (x, (x_lb,x_ub)) S(x)@ is a recurrence union over
--       an (int) iterator @x@ taking values in @x_lb .. x_ub@,
--       i.e., @union_{x = x_lb .. x_ub} S(x)@
data SymMRefs = Leaf (Lmad.LMAD (SoP Sym.Symbol))
              | FinU (S.Set SymMRefs)
              | RecU (VName, DomRange) SymMRefs

-- | A symbolic predicate in DNF form.
--   @RecAnd (x, (x_lb,x_ub)) P(x)@ denotes a conjunctive recurrence,
--     i.e.,   @AND_{x = x_lb .. x_ub} P(x)@
data GenPred = GthEq0 (SoP Sym.Symbol)
             | FinDNF [[GenPred]]
             | RecAnd (VName, DomRange) GenPred

-- | Special Properties
data SpecProp = Inj | MonE | MonS | Bij

-- | @SymPred@ refers to either:
--     1. some symbolic predicate @GenPred@, or
--     2. verification of a specialized property, e.g.,
--          @Spec Injective (x, (lb,ub)) f(x)@ denotes the predicate
--          that tests whether function @f : [lb,ub]@ is injective.
data SymPred = Some GenPred
             | Spec SpecProp VName (SoP Sym.Symbol)

-- | Per-dimension memory-reference set:
--     @Bottom@ denotes failure to aggregate the references
--     @DimMemRef@ agregates references as a symbolic union of
--       memory references @SymMrefs@ whose is guaranteed to be
--       a valid overestimation of the runtime dependency set
--       whenever @SymPred@ holds. If it does not that @Bottom@.
data DimMemRef = Bottom --FailKind 
               | DimMemRef SymMRefs SymPred

--data FailKind   = UnknownFail | AggregFail
--data ApproxKind = UnknownApp | Branch 

-- | Representation of dependency sets as an index function:
--    1. @idom@ represents a set of bound iterators; @VName@
--        denotes the iduction variable and @Range@ its
--        corresponding range. The list length should equal
--        the rank of the array that is the sink of the dependency.
--    2. @deps@ denotes a list of memory-reference sets @DimMemRef@,
--        one for each dimension of the source-of-dependency array.
--    3. @reqs@ denotes a set of sufficient conditions under which
--        this summary is valid, e.g., if an array is monotonic or
--        is a permutation of its space. 
--    4. @approx@ may denote the kind of approaximation
data IxfDep = IxfDep
  { idom :: [(VName, DomRange)]
  , deps :: [ DimMemRef ]
--  , reqs :: S.Set SymPred
--  , approx :: S.Set ApproxKind 
  }

-- | A dependency set is represented as a set of index-function
--     dependencies @ixfnDeps@ (over various domains). If the domains
--     are knwon to be disjoint then @disjDoms@ can be set to @True@.
data DepSummary = DepSum
  { disjDoms :: Bool
  , ixfnDeps :: S.Set IxfDep
  }

-- | The final dependences are represented as:
--     1. A global summary @all_deps@ that documents all dependencies
--        between the src and sink arrays, and
--     2. A map that binds a use source of some input array @A@ to the
--        dependency summary that it generated. This is neccessary for
--        substituting the input with its gather-lifted version, a.k.a,
--        the sparse-efficient gather case. For example, consider: 
--           @for i < m do@
--           @  s = 0 @
--           @  for j < n do@
--           @    s += A[i, j] // PP1@
--           @  X[j] = s // PP2@
--        The key @( [(i, (0,m-1)), (j, (0,n-1))] , [i,j] )@ is bound
--          to @( DepSum True { i in 0 .. m-1 => [i, 0 + (n:1)] }, s += A[i,j] )@,
--          i.e., the source stm @s += A[i,j]@ at PP1 accesses index @[i,j]@ of
--          input array @A@ within the domain @ 0 <= i < m, 0 <= j < n@ and
--          its aggregation across the @for j@ loop generates at PP2 the
--          per-dimension Lmads: @[ i, 0 + (n:1) ]@.
data FinDeps = FinDeps
  { all_deps :: DepSummary
  , src_deps :: M.Map (IterDom, [SoP Sym.Symbol]) (DepSummary, Stm SOACS)
  } 

-- | Finally the dependece table maps a source-sink pair of variable
--     names to the corresponding dependency set @FinDeps@.
type DepTab = M.Map (VName, VName) FinDeps

-------------------------
--- Utility Functions ---
-------------------------

applyUnOp2Scal :: UnOp -> VName -> ScalInd -> ScalInd
applyUnOp2Scal (Complement _) _ (JustSoP sop) =
  JustSoP $ int2SoP 0 .-. sop
applyUnOp2Scal (Complement _) _ (DisjSoP inp) =
  let f (dom, sop) = (dom, int2SoP 0 .-. sop)
  in  DisjSoP $ map f inp
applyUnOp2Scal _ def_nm _ =
  JustSoP $ sym2SoP $ Sym.Var def_nm

applyBinOp2Scal :: BinOp -> VName -> IterDom -> ScalInd -> ScalInd -> SpJacM ScalInd
applyBinOp2Scal bop def_nm glb_dom scal1 scal2
  | Add{} <- bop = bopHelp (.+.) def_nm glb_dom scal1 scal2
  | Sub{} <- bop = bopHelp (.-.) def_nm glb_dom scal1 scal2
  | Mul{} <- bop = bopHelp (.*.) def_nm glb_dom scal1 scal2
  | True = pure $ JustSoP $ sym2SoP $ Sym.Var def_nm

-- | Apply a SoP binary operation piecewise. If any required intersection
-- cannot be established, conservatively return the definition variable.
bopHelp :: (SoP Sym.Symbol -> SoP Sym.Symbol -> SoP Sym.Symbol) ->
           VName -> IterDom -> ScalInd -> ScalInd -> SpJacM ScalInd
bopHelp f def_nm glb_dom scal1 scal2 = do
  intersections <- combineScalPieces f (scalPieces scal1) (scalPieces scal2)
  pieces <- maybe (pure []) (unifyScalPieces glb_dom) intersections
  pure $ case pieces of
    [] -> fallback
    [(dom, sop)] | M.null dom -> JustSoP sop
    _ -> DisjSoP pieces
  where
    fallback = JustSoP $ sym2SoP $ Sym.Var def_nm

type ScalPiece = (IterDom, SoP Sym.Symbol)

-- | Convert a scalar representation into a uniform list of domain/value
-- pieces. 'JustSoP' is valid over the whole current domain, represented by
-- the empty refinement map.
scalPieces :: ScalInd -> [ScalPiece]
scalPieces (JustSoP sop) = [(M.empty, sop)]
scalPieces (DisjSoP pieces) = pieces

-- | Choose a provable maximum of two bounds. The result is 'Nothing' when
-- Fourier-Motzkin cannot establish either ordering.
chooseMaxBound :: SoP Sym.Symbol -> SoP Sym.Symbol -> SpJacM (Maybe (SoP Sym.Symbol))
chooseMaxBound x y = do
  xLeY <- x FM.$<=$ y
  if xLeY
    then pure $ Just y
    else do
      yLeX <- y FM.$<=$ x
      pure $ if yLeX then Just x else Nothing

-- | Choose a provable minimum of two bounds; 'Nothing' means their ordering
-- could not be established.
chooseMinBound :: SoP Sym.Symbol -> SoP Sym.Symbol -> SpJacM (Maybe (SoP Sym.Symbol))
chooseMinBound x y = do
  xLeY <- x FM.$<=$ y
  if xLeY
    then pure $ Just x
    else do
      yLeX <- y FM.$<=$ x
      pure $ if yLeX then Just y else Nothing

-- | Intersect two inclusive integer ranges. Outer 'Nothing' means the
-- intersection is unknown; 'Just Nothing' means it is provably empty.
intersectDomRange :: DomRange -> DomRange -> SpJacM (Maybe (Maybe DomRange))
intersectDomRange (DomRange lb1 ub1) (DomRange lb2 ub2) = do
  leftDisjoint <- ub1 FM.$<$ lb2
  rightDisjoint <- ub2 FM.$<$ lb1
  if leftDisjoint || rightDisjoint
    then pure $ Just Nothing
    else do
      lower <- chooseMaxBound lb1 lb2
      upper <- chooseMinBound ub1 ub2
      case (lower, upper) of
        (Just lb, Just ub) -> do
          ordered <- lb FM.$<=$ ub
          if ordered
            then pure $ Just $ Just $ DomRange lb ub
            else do
              empty <- ub FM.$<$ lb
              pure $ if empty then Just Nothing else Nothing
        _ -> pure Nothing

-- | Intersect two domains, one inclusive interval per constrained iterator.
-- The nested 'Maybe' distinguishes an unknown intersection from a proven
-- empty one, as in 'intersectDomRange'.
intersectIterDom :: IterDom -> IterDom -> SpJacM (Maybe (Maybe IterDom))
intersectIterDom dom1 dom2 =
  foldM intersectIterator (Just $ Just M.empty) iterators
  where
    iterators = S.toList $ M.keysSet dom1 <> M.keysSet dom2

    intersectIterator Nothing _ = pure Nothing
    intersectIterator (Just Nothing) _ = pure $ Just Nothing
    intersectIterator (Just (Just dom)) iterator =
      case (M.lookup iterator dom1, M.lookup iterator dom2) of
        (Nothing, Nothing) -> pure $ Just $ Just dom
        (Just domRange, Nothing) -> pure $ Just $ Just $ M.insert iterator domRange dom
        (Nothing, Just domRange) -> pure $ Just $ Just $ M.insert iterator domRange dom
        (Just range1, Just range2) -> do
          intersection <- intersectDomRange range1 range2
          pure $ case intersection of
            Nothing -> Nothing
            Just Nothing -> Just Nothing
            Just (Just domRange) -> Just $ Just $ M.insert iterator domRange dom

-- | Check whether two ranges have provably equal lower and upper bounds.
-- Returns False when equality cannot be proven.
sameDomRange :: DomRange -> DomRange -> SpJacM Bool
sameDomRange (DomRange lb1 ub1) (DomRange lb2 ub2) = do
  sameLower <- lb1 FM.$==$ lb2
  sameUpper <- ub1 FM.$==$ ub2
  pure $ sameLower && sameUpper

-- | Check whether two domains have different ranges for an iterator.
-- Missing constraints are considered different from present constraints;
-- equal ranges must be proven equal with Fourier-Motzkin.
iterDomRangesDiffer :: IterDom -> IterDom -> VName -> SpJacM Bool
iterDomRangesDiffer left right iterator =
  case (M.lookup iterator left, M.lookup iterator right) of
    (Just range1, Just range2) -> not <$> sameDomRange range1 range2
    (Nothing, Nothing) -> pure False
    _ -> pure True

-- | Check whether two ranges overlap or are adjacent, and return their
-- interval hull. 'Nothing' means their union is not one inclusive interval,
-- or the required bound ordering is unknown.
unionDomRange :: DomRange -> DomRange -> SpJacM (Maybe DomRange)
unionDomRange (DomRange lb1 ub1) (DomRange lb2 ub2) = do
  lower <- chooseMinBound lb1 lb2
  upper <- chooseMaxBound ub1 ub2
  case (lower, upper) of
    (Just lb, Just ub) -> do
      leftTouches <- lb1 FM.$<=$ (ub2 .+. int2SoP 1)
      rightTouches <- lb2 FM.$<=$ (ub1 .+. int2SoP 1)
      pure $ if leftTouches && rightTouches then Just (DomRange lb ub) else Nothing
    _ -> pure Nothing

-- | Expand an omitted iterator constraint to its global iteration range.
completeIterDom :: IterDom -> IterDom -> IterDom
completeIterDom globalDom = (`M.union` globalDom)

-- | Normalize a piece's domain against the global iteration space, then
-- return the same value over that minimized refinement.
normalizeScalPiece :: IterDom -> ScalPiece -> SpJacM ScalPiece
normalizeScalPiece globalDom (dom, sop) = do
  dom' <- foldM removeGlobal dom (M.toList globalDom)
  pure (dom', sop)
  where
    removeGlobal acc (iterator, globalRange) =
      case M.lookup iterator acc of
        Just domRange -> do
          isGlobal <- sameDomRange domRange globalRange
          pure $ if isGlobal then M.delete iterator acc else acc
        Nothing -> pure acc

-- | Test whether every interval of @inner@ is contained in the corresponding
-- interval of @outer@. False includes cases where containment is unknown.
iterDomContains :: IterDom -> IterDom -> SpJacM Bool
iterDomContains outer inner = foldM containsIterator True iterators
  where
    iterators = S.toList $ M.keysSet outer <> M.keysSet inner

    containsIterator False _ = pure False
    containsIterator True iterator =
      case (M.lookup iterator outer, M.lookup iterator inner) of
        (Just (DomRange outerLb outerUb), Just (DomRange innerLb innerUb)) -> do
          lowerContains <- outerLb FM.$<=$ innerLb
          upperContains <- innerUb FM.$<=$ outerUb
          pure $ lowerContains && upperContains
        (Nothing, Nothing) -> pure True
        _ -> pure False

-- | Try to merge two equal-valued pieces. Their union must be representable
-- as one domain: one domain contains the other, or they differ only in one
-- iterator with overlapping or adjacent ranges.
mergeEqualScalPieces :: IterDom -> ScalPiece -> ScalPiece -> SpJacM (Maybe ScalPiece)
mergeEqualScalPieces globalDom (dom1, sop1) (dom2, sop2)
  | sop1 /= sop2 = pure Nothing
  | otherwise = do
      let full1 = completeIterDom globalDom dom1
          full2 = completeIterDom globalDom dom2
      firstContainsSecond <- iterDomContains full1 full2
      secondContainsFirst <- iterDomContains full2 full1
      if firstContainsSecond
        then Just <$> normalizeScalPiece globalDom (full1, sop1)
        else
          if secondContainsFirst
            then Just <$> normalizeScalPiece globalDom (full2, sop2)
            else mergeOneIterator full1 full2
  where
    mergeOneIterator full1 full2 = do
      let iterators = S.toList $ M.keysSet full1 <> M.keysSet full2
      differing <- filterM (iterDomRangesDiffer full1 full2) iterators
      case differing of
        [iterator] ->
          case (M.lookup iterator full1, M.lookup iterator full2) of
            (Just range1, Just range2) -> do
              mergedRange <- unionDomRange range1 range2
              traverse
                (\newRange -> normalizeScalPiece globalDom (M.insert iterator newRange full1, sop1))
                mergedRange
            _ -> pure Nothing
        _ -> pure Nothing

-- | Recognize a point interval using structural equality or a Fourier-Motzkin
-- proof. The result is its value, or 'Nothing' if it is not provably a point.
pointValue :: DomRange -> SpJacM (Maybe (SoP Sym.Symbol))
pointValue (DomRange lb ub)
  | lb == ub = pure $ Just lb
  | otherwise = do
      equal <- lb FM.$==$ ub
      pure $ if equal then Just lb else Nothing

-- | Extend a piece from a point to the union with another interval when
-- substituting the point into the other value yields the point's value. The
-- caller must have established that the pieces agree on other iterators.
mergePointWithPiece :: IterDom -> VName -> ScalPiece -> DomRange -> ScalPiece -> DomRange -> SpJacM (Maybe ScalPiece)
mergePointWithPiece globalDom iterator (pointDom, pointSop) pointRange (_, otherSop) otherRange = do
  mpoint <- pointValue pointRange
  case mpoint of
    Nothing -> pure Nothing
    Just point -> do
      let specialized = substituteOne (Sym.Var iterator, point) otherSop
      if specialized /= pointSop
        then pure Nothing
        else do
          mergedRange <- unionDomRange pointRange otherRange
          traverse
            (\newRange -> normalizeScalPiece globalDom (M.insert iterator newRange pointDom, otherSop))
            mergedRange

-- | Merge two pieces whose domains differ in one iterator by checking both
-- orientations of the point-specialization rule.
mergePointPieces :: IterDom -> VName -> ScalPiece -> DomRange -> ScalPiece -> DomRange -> SpJacM (Maybe ScalPiece)
mergePointPieces globalDom iterator piece1 range1 piece2 range2 = do
  leftPoint <- mergePointWithPiece globalDom iterator piece1 range1 piece2 range2
  case leftPoint of
    Just merged -> pure $ Just merged
    Nothing -> mergePointWithPiece globalDom iterator piece2 range2 piece1 range1

-- | Try all supported merge rules for two scalar pieces. 'Nothing' means no
-- merge was proven; a returned piece has the same value on the union domain.
mergeScalPieces :: IterDom -> ScalPiece -> ScalPiece -> SpJacM (Maybe ScalPiece)
mergeScalPieces globalDom piece1@(dom1, _) piece2@(dom2, _) = do
  equalValueMerge <- mergeEqualScalPieces globalDom piece1 piece2
  case equalValueMerge of
    Just merged -> pure $ Just merged
    Nothing -> do
      let full1 = completeIterDom globalDom dom1
          full2 = completeIterDom globalDom dom2
          iterators = S.toList $ M.keysSet full1 <> M.keysSet full2
      differing <- filterM (iterDomRangesDiffer full1 full2) iterators
      case differing of
        [iterator] ->
          case (M.lookup iterator full1, M.lookup iterator full2) of
            (Just range1, Just range2) ->
              mergePointPieces globalDom iterator piece1 range1 piece2 range2
            _ -> pure Nothing
        _ -> pure Nothing
-- | Repeatedly merge pairs until no supported merge remains. Each successful
-- step replaces two disjoint pieces with one equivalent piece.
unifyScalPieces :: IterDom -> [ScalPiece] -> SpJacM [ScalPiece]
unifyScalPieces globalDom pieces = do
  merged <- findMerge [] pieces
  maybe (pure pieces) (unifyScalPieces globalDom) merged
  where
    findMerge _ [] = pure Nothing
    findMerge prefix (piece : rest) = do
      partner <- findPartner [] rest
      case partner of
        Just (mergedPiece, suffix) ->
          pure $ Just (reverse prefix <> (mergedPiece : suffix))
        Nothing -> findMerge (piece : prefix) rest
      where
        findPartner _ [] = pure Nothing
        findPartner before (candidate : suffix) = do
          merged <- mergeScalPieces globalDom piece candidate
          case merged of
            Just mergedPiece -> pure $ Just (mergedPiece, reverse before <> suffix)
            Nothing -> findPartner (candidate : before) suffix

-- | Apply a scalar operation to every pair of pieces. 'Nothing' means at
-- least one pair's domain intersection was unknown, so the caller must use
-- its conservative fallback. Provably empty pair intersections are skipped.
combineScalPieces :: (SoP Sym.Symbol -> SoP Sym.Symbol -> SoP Sym.Symbol) -> [ScalPiece] -> [ScalPiece] -> SpJacM (Maybe [ScalPiece])
combineScalPieces f pieces1 pieces2 =
  foldM combinePair (Just []) [(piece1, piece2) | piece1 <- pieces1, piece2 <- pieces2]
  where
    combinePair Nothing _ = pure Nothing
    combinePair (Just acc) ((dom1, sop1), (dom2, sop2)) = do
      intersection <- intersectIterDom dom1 dom2
      pure $ case intersection of
        Nothing -> Nothing
        Just Nothing -> Just acc
        Just (Just dom) -> Just $ acc <> [(dom, f sop1 sop2)]

