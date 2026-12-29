{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Definition of /Second-Order Array Combinators/ (SOACs), which are
-- the main form of parallelism in the early stages of the compiler.
module Futhark.IR.SOACS.SOAC
  ( SOAC (..),
    ScremaForm (..),
    HistOp (..),
    Scan (..),
    scanResults,
    singleScan,
    Reduce (..),
    redResults,
    singleReduce,

    -- * Utility
    composeBinds,
    scremaType,
    soacType,
    flatMapNonuniform,
    flatMapRowTypes,
    flatMapUniformTypes,
    flatMapSplitMeta,
    flatMapSplitValues,
    typeCheckSOAC,
    mkIdentityLambda,
    nilFn,
    maposcanomapSOAC,
    scanomapSOAC,
    redomapSOAC,
    scanSOAC,
    reduceSOAC,
    mapSOAC,
    isMaposcanomapSOAC,
    isRedomapSOAC,
    isScanSOAC,
    isReduceSOAC,
    isMapSOAC,
    ppScrema,
    ppHist,
    ppStream,

    -- * Generic traversal
    SOACMapper (..),
    identitySOACMapper,
    mapSOACM,
    traverseSOACBodies,
  )
where

import Control.Category
import Control.Monad
import Control.Monad.Identity
import Control.Monad.State.Strict
import Control.Monad.Writer
import Data.Either (partitionEithers)
import Data.List (intersperse)
import Data.Map.Strict qualified as M
import Data.Maybe
import Futhark.Analysis.Alias qualified as Alias
import Futhark.Analysis.DataDependencies
import Futhark.Analysis.Metrics
import Futhark.Analysis.PrimExp.Convert
import Futhark.Analysis.SymbolTable qualified as ST
import Futhark.Construct
import Futhark.IR
import Futhark.IR.Aliases (Aliases, CanBeAliased (..))
import Futhark.IR.Prop.Aliases
import Futhark.IR.TypeCheck qualified as TC
import Futhark.Optimise.Simplify.Rep
import Futhark.Transform.Rename
import Futhark.Transform.Substitute
import Futhark.Util (chunks, maybeNth, splitAt3)
import Futhark.Util.Pretty (Doc, align, comma, commasep, docText, parens, ppTuple', pretty, (<+>), (</>))
import Futhark.Util.Pretty qualified as PP
import Prelude hiding (id, (.))

-- | A second-order array combinator (SOAC).
data SOAC rep
  = Stream SubExp [VName] [SubExp] (Lambda rep)
  | -- | @Hist <length> <input arrays> <dest-arrays-and-ops> <bucket fun>@
    --
    -- The final lambda produces indexes and values for the t'HistOp's.
    Hist SubExp [VName] [HistOp rep] (Lambda rep)
  | -- FIXME: this should not be here
    JVP Shape [SubExp] [SubExp] (Lambda rep)
  | -- FIXME: this should not be here
    VJP Shape [SubExp] [SubExp] (Lambda rep)
  | -- FIXME: this should not be here
    WithVJP [SubExp] (Lambda rep) (Lambda rep)
  | -- | A combination of scan, reduction, and map.  The first
    -- t'SubExp' is the size of the input arrays.
    Screma SubExp [VName] (ScremaForm rep)
  | -- | Nonuniform map where the nonuniform results are implicitly concatenated.
    -- The 'ExtLambda' first returns a size @k@, then its value results, each of
    -- which is either /nonuniform/ (an array with @k@ as its outermost size) or
    -- /uniform/ (not mentioning @k@ at all). The size @k@ may be used *only* as
    -- an outermost dimension.
    --
    -- For input of length @n@ returns the following:
    --
    -- * An integer @m@ denoting the size of the data arrays.
    --
    -- * The "shape array" of type @[n]i64@, giving the size of each segment.
    --   This array sums to @m@.
    --
    -- * The "flag array" of type @[m]bool@, indicating for each element when a
    --   new segment begins.
    --
    -- * The "offset array" of type @[n]i64@, indicating for each segment where
    --   its values begin in the data array.
    --
    -- * Finally one array per value result of the lambda, in the same order: a
    --   nonuniform result becomes its concatenation across all iterations, of
    --   outer size @[m]@, and a uniform result the collection of its values, of
    --   outer size @[n]@.
    FlatMap SubExp [VName] (ExtLambda rep)
  deriving (Eq, Ord, Show)

-- | Information about computing a single histogram.
data HistOp rep = HistOp
  { histShape :: Shape,
    -- | Race factor @RF@ means that only @1/RF@
    -- bins are used.
    histRaceFactor :: SubExp,
    histDest :: [VName],
    histNeutral :: [SubExp],
    histOp :: Lambda rep
  }
  deriving (Eq, Ord, Show)

-- | The essential parts of a 'Screma' factored out (everything
-- except the input arrays).
data ScremaForm rep = ScremaForm
  { -- | The "main" lambda of the Screma. For a map, this is
    -- equivalent to 'isMapSOAC'. Note that the meaning of the return
    -- value of this lambda depends crucially on exactly which Screma
    -- this is. The parameters will correspond exactly to elements of
    -- the input arrays, however.
    scremaLambda :: Lambda rep,
    scremaScans :: [Scan rep],
    scremaReduces :: [Reduce rep],
    scremaPostLambda :: Lambda rep
  }
  deriving (Eq, Ord, Show)

singleBinOp :: (Buildable rep) => [Lambda rep] -> Lambda rep
singleBinOp lams =
  Lambda
    { lambdaParams = concatMap xParams lams ++ concatMap yParams lams,
      lambdaReturnType = concatMap lambdaReturnType lams,
      lambdaBody =
        mkBody
          (mconcat (map (bodyStms . lambdaBody) lams))
          (concatMap (bodyResult . lambdaBody) lams)
    }
  where
    xParams lam = take (length (lambdaReturnType lam)) (lambdaParams lam)
    yParams lam = drop (length (lambdaReturnType lam)) (lambdaParams lam)

-- | How to compute a single scan result.
data Scan rep = Scan
  { scanLambda :: Lambda rep,
    scanNeutral :: [SubExp]
  }
  deriving (Eq, Ord, Show)

-- | What are the sizes of reduction results produced by these t'Scan's?
scanSizes :: [Scan rep] -> [Int]
scanSizes = map (length . scanNeutral)

-- | How many reduction results are produced by these t'Scan's?
scanResults :: [Scan rep] -> Int
scanResults = sum . scanSizes

-- | Combine multiple scan operators to a single operator.
singleScan :: (Buildable rep) => [Scan rep] -> Scan rep
singleScan scans =
  let scan_nes = concatMap scanNeutral scans
      scan_lam = singleBinOp $ map scanLambda scans
   in Scan scan_lam scan_nes

-- | How to compute a single reduction result.
data Reduce rep = Reduce
  { redComm :: Commutativity,
    redLambda :: Lambda rep,
    redNeutral :: [SubExp]
  }
  deriving (Eq, Ord, Show)

-- | What are the sizes of reduction results produced by these t'Reduce's?
redSizes :: [Reduce rep] -> [Int]
redSizes = map (length . redNeutral)

-- | How many reduction results are produced by these t'Reduce's?
redResults :: [Reduce rep] -> Int
redResults = sum . redSizes

-- | Combine multiple reduction operators to a single operator.
singleReduce :: (Buildable rep) => [Reduce rep] -> Reduce rep
singleReduce reds =
  let red_nes = concatMap redNeutral reds
      red_lam = singleBinOp $ map redLambda reds
   in Reduce (mconcat (map redComm reds)) red_lam red_nes

-- | The types produced by a single 'Screma', given the size of the
-- input array.
scremaType :: SubExp -> ScremaForm rep -> [Type]
scremaType w (ScremaForm _map_lam _scans reds post_lam) =
  red_tps <> fmap (`arrayOfRow` w) (lambdaReturnType post_lam)
  where
    red_tps = concatMap (lambdaReturnType . redLambda) reds

-- | Creates let-bindings to compose two lambda functions (producer →
-- consumer).
--
-- When composing two operations where the outputs of one lambda
-- (producer) flow into the inputs of another lambda (consumer), this
-- function generates the necessary let-bindings that connect matching
-- outputs to inputs.
--
-- The function looks for outputs from the producer that correspond to
-- inputs expected by the consumer, and creates bindings like: let
-- consumer_param = producer_result
--
-- This allows the two lambdas to be composed into a operation.
--
-- Returns: Statements containing let-bindings for each matched
-- producer output → consumer input pair. Preserves certificates from
-- the producer results.
--
-- Example: If out_p[i] == inp_c[j], then producer's result[i] is
-- bound to consumer's parameter[j]. Unmatched outputs (producer
-- results not consumed) are omitted.
composeBinds ::
  (Buildable rep, Ord a) =>
  -- | Producer lambda
  Lambda rep ->
  -- | Producer outputs to match
  [a] ->
  -- | Consumer inputs to match
  [a] ->
  -- | Consumer lambda
  Lambda rep ->
  -- | Let-bindings connecting them
  Stms rep
composeBinds lam_p out_p inp_c lam_c =
  stmsFromList . mapMaybe bindResToPar $ zip3 out_p res_p ts_p
  where
    ts_p = lambdaReturnType lam_p
    res_p = bodyResult $ lambdaBody lam_p

    inp_c_map =
      M.fromList . zip inp_c $ paramName <$> lambdaParams lam_c

    bindResToPar (out, res, t) =
      case M.lookup out inp_c_map of
        Just name ->
          Just $ certify cs $ mkLet [Ident name t] $ BasicOp $ SubExp e
          where
            SubExpRes cs e = res
        Nothing -> Nothing

-- | Construct a lambda that takes parameters of the given types and
-- simply returns them unchanged.
mkIdentityLambda ::
  (Buildable rep, MonadFreshNames m) =>
  [Type] ->
  m (Lambda rep)
mkIdentityLambda ts = do
  params <- mapM (newParam "x") ts
  pure
    Lambda
      { lambdaParams = params,
        lambdaBody = mkBody mempty $ varsRes $ map paramName params,
        lambdaReturnType = ts
      }

-- | A lambda with no parameters that returns no values.
nilFn :: (Buildable rep) => Lambda rep
nilFn = Lambda mempty mempty (mkBody mempty mempty)

-- | Construct a Screma with possibly multiple scans, and the given
-- map function.
scanomapSOAC ::
  (Buildable rep, MonadFreshNames m) =>
  [Scan rep] ->
  Lambda rep ->
  m (ScremaForm rep)
scanomapSOAC scans lam =
  ScremaForm lam scans [] <$> mkIdentityLambda (lambdaReturnType lam)

-- | Construct a Screma with possibly multiple scans,
-- the given map function, and a given post lambda.
maposcanomapSOAC ::
  (Buildable rep, MonadFreshNames m) =>
  Lambda rep ->
  [Scan rep] ->
  Lambda rep ->
  m (ScremaForm rep)
maposcanomapSOAC pre_lam [] post_lam = do
  new_post_lam <- mkIdentityLambda $ lambdaReturnType post_lam
  let new_pre_lam =
        Lambda
          { lambdaParams = lambdaParams pre_lam,
            lambdaReturnType = lambdaReturnType post_lam,
            lambdaBody = mkBody new_stms new_res
          }
  pure $ ScremaForm new_pre_lam [] [] new_post_lam
  where
    new_res = bodyResult $ lambdaBody post_lam
    stmsFromLam = bodyStms . lambdaBody
    deps = [0 .. length $ lambdaReturnType pre_lam]
    new_stms =
      stmsFromLam pre_lam
        <> composeBinds pre_lam deps deps post_lam
        <> stmsFromLam post_lam
maposcanomapSOAC lam scans post_lam =
  pure $ ScremaForm lam scans [] post_lam

-- | Construct a Screma with possibly multiple reductions, and
-- the given map function.
redomapSOAC ::
  (Buildable rep, MonadFreshNames m) =>
  [Reduce rep] ->
  Lambda rep ->
  m (ScremaForm rep)
redomapSOAC reds lam = ScremaForm lam [] reds <$> mkIdentityLambda map_ts
  where
    map_ts = drop (redResults reds) $ lambdaReturnType lam

-- | Construct a Screma with possibly multiple scans, and identity map
-- function.
scanSOAC ::
  (Buildable rep, MonadFreshNames m) =>
  [Scan rep] ->
  m (ScremaForm rep)
scanSOAC scans = scanomapSOAC scans =<< mkIdentityLambda ts
  where
    ts = concatMap (lambdaReturnType . scanLambda) scans

-- | Construct a Screma with possibly multiple reductions, and
-- identity map function.
reduceSOAC ::
  (Buildable rep, MonadFreshNames m) =>
  [Reduce rep] ->
  m (ScremaForm rep)
reduceSOAC reds = redomapSOAC reds =<< mkIdentityLambda ts
  where
    ts = concatMap (lambdaReturnType . redLambda) reds

-- | Construct a Screma corresponding to a map.
mapSOAC ::
  (Buildable rep, MonadFreshNames m) =>
  Lambda rep ->
  m (ScremaForm rep)
mapSOAC lam = do
  post_lam <- mkIdentityLambda $ lambdaReturnType lam
  pure $ ScremaForm lam [] [] post_lam

-- | Does this Screma correspond to a map-scan-map composition?
isMaposcanomapSOAC :: ScremaForm rep -> Maybe (Lambda rep, [Scan rep], Lambda rep)
isMaposcanomapSOAC (ScremaForm map_lam scans reds post_lam) = do
  guard $ null reds
  guard $ not $ null scans
  pure (post_lam, scans, map_lam)

-- | Does this Screma correspond to pure scan?
isScanSOAC :: ScremaForm rep -> Maybe [Scan rep]
isScanSOAC form = do
  (post_lam, scans, map_lam) <- isMaposcanomapSOAC form
  guard $ isIdentityLambda post_lam
  guard $ isIdentityLambda map_lam
  guard $ length (lambdaReturnType map_lam) == scanResults scans
  pure scans

-- | Does this Screma correspond to a reduce-map composition?
isRedomapSOAC :: ScremaForm rep -> Maybe ([Reduce rep], Lambda rep)
isRedomapSOAC (ScremaForm map_lam scans reds post_lam) = do
  guard $ null scans
  guard $ not $ null reds
  guard $ isIdentityLambda post_lam
  pure (reds, map_lam)

-- | Does this Screma correspond to a pure reduce?
isReduceSOAC :: ScremaForm rep -> Maybe [Reduce rep]
isReduceSOAC form = do
  (reds, map_lam) <- isRedomapSOAC form
  guard $ isIdentityLambda map_lam
  guard $ length (lambdaReturnType map_lam) == redResults reds
  pure reds

-- | Does this Screma correspond to a simple map, without any
-- reduction or scan results?
isMapSOAC :: ScremaForm rep -> Maybe (Lambda rep)
isMapSOAC (ScremaForm map_lam scans reds post_lam) = do
  guard $ null scans
  guard $ null reds
  guard $ isIdentityLambda post_lam
  pure map_lam

-- | Like t'Mapper', but just for 'SOAC's.
data SOACMapper frep trep m = SOACMapper
  { mapOnSOACSubExp :: SubExp -> m SubExp,
    mapOnSOACLambda :: Lambda frep -> m (Lambda trep),
    mapOnSOACExtLambda :: ExtLambda frep -> m (ExtLambda trep),
    mapOnSOACVName :: VName -> m VName
  }

-- | A mapper that simply returns the SOAC verbatim.
identitySOACMapper :: forall rep m. (Monad m) => SOACMapper rep rep m
identitySOACMapper =
  SOACMapper
    { mapOnSOACSubExp = pure,
      mapOnSOACLambda = pure,
      mapOnSOACExtLambda = pure,
      mapOnSOACVName = pure
    }

-- | Map a monadic action across the immediate children of a
-- SOAC.  The mapping does not descend recursively into subexpressions
-- and is done left-to-right.
mapSOACM ::
  (Monad m) =>
  SOACMapper frep trep m ->
  SOAC frep ->
  m (SOAC trep)
mapSOACM tv (JVP shape args vec lam) =
  JVP
    <$> mapM (mapOnSOACSubExp tv) shape
    <*> mapM (mapOnSOACSubExp tv) args
    <*> mapM (mapOnSOACSubExp tv) vec
    <*> mapOnSOACLambda tv lam
mapSOACM tv (VJP shape args vec lam) =
  VJP
    <$> mapM (mapOnSOACSubExp tv) shape
    <*> mapM (mapOnSOACSubExp tv) args
    <*> mapM (mapOnSOACSubExp tv) vec
    <*> mapOnSOACLambda tv lam
mapSOACM tv (WithVJP args lam0 lam1) =
  WithVJP
    <$> mapM (mapOnSOACSubExp tv) args
    <*> mapOnSOACLambda tv lam0
    <*> mapOnSOACLambda tv lam1
mapSOACM tv (Stream size arrs accs lam) =
  Stream
    <$> mapOnSOACSubExp tv size
    <*> mapM (mapOnSOACVName tv) arrs
    <*> mapM (mapOnSOACSubExp tv) accs
    <*> mapOnSOACLambda tv lam
mapSOACM tv (Hist w arrs ops bucket_fun) =
  Hist
    <$> mapOnSOACSubExp tv w
    <*> mapM (mapOnSOACVName tv) arrs
    <*> mapM
      ( \(HistOp shape rf op_arrs nes op) ->
          HistOp
            <$> mapM (mapOnSOACSubExp tv) shape
            <*> mapOnSOACSubExp tv rf
            <*> mapM (mapOnSOACVName tv) op_arrs
            <*> mapM (mapOnSOACSubExp tv) nes
            <*> mapOnSOACLambda tv op
      )
      ops
    <*> mapOnSOACLambda tv bucket_fun
mapSOACM tv (Screma w arrs (ScremaForm map_lam scans reds post_lam)) =
  Screma
    <$> mapOnSOACSubExp tv w
    <*> mapM (mapOnSOACVName tv) arrs
    <*> ( ScremaForm
            <$> mapOnSOACLambda tv map_lam
            <*> mapM (mapOnSOACScan tv) scans
            <*> mapM (mapOnSOACReduce tv) reds
            <*> mapOnSOACLambda tv post_lam
        )
mapSOACM tv (FlatMap w arrs lam) =
  FlatMap
    <$> mapOnSOACSubExp tv w
    <*> mapM (mapOnSOACVName tv) arrs
    <*> mapOnSOACExtLambda tv lam

mapOnSOACScan :: (Monad m) => SOACMapper frep trep m -> Scan frep -> m (Scan trep)
mapOnSOACScan tv (Scan red_lam red_nes) =
  Scan
    <$> mapOnSOACLambda tv red_lam
    <*> mapM (mapOnSOACSubExp tv) red_nes

mapOnSOACReduce :: (Monad m) => SOACMapper frep trep m -> Reduce frep -> m (Reduce trep)
mapOnSOACReduce tv (Reduce comm red_lam red_nes) =
  Reduce comm
    <$> mapOnSOACLambda tv red_lam
    <*> mapM (mapOnSOACSubExp tv) red_nes

-- | A helper for defining 'TraverseOpBodies'.
traverseSOACBodies :: (Monad m) => OpBodyTraverser m (SOAC rep) rep
traverseSOACBodies f = mapSOACM mapper
  where
    mapper =
      identitySOACMapper
        { mapOnSOACLambda = traverseLambdaBodies f,
          mapOnSOACExtLambda = traverseLambdaBodies f
        }

instance (ASTRep rep) => FreeIn (Scan rep) where
  freeIn' (Scan lam ne) = freeIn' lam <> freeIn' ne

instance (ASTRep rep) => FreeIn (Reduce rep) where
  freeIn' (Reduce _ lam ne) = freeIn' lam <> freeIn' ne

instance (ASTRep rep) => FreeIn (ScremaForm rep) where
  freeIn' (ScremaForm scans reds lam post_lam) =
    freeIn' scans <> freeIn' reds <> freeIn' lam <> freeIn' post_lam

instance (ASTRep rep) => FreeIn (HistOp rep) where
  freeIn' (HistOp w rf dests nes lam) =
    freeIn' w <> freeIn' rf <> freeIn' dests <> freeIn' nes <> freeIn' lam

instance (ASTRep rep) => FreeIn (SOAC rep) where
  freeIn' = flip execState mempty . mapSOACM free
    where
      walk f x = modify (<> f x) >> pure x
      free =
        SOACMapper
          { mapOnSOACSubExp = walk freeIn',
            mapOnSOACLambda = walk freeIn',
            mapOnSOACExtLambda = walk freeIn',
            mapOnSOACVName = walk freeIn'
          }

instance (ASTRep rep) => Substitute (SOAC rep) where
  substituteNames subst =
    runIdentity . mapSOACM substitute
    where
      substitute =
        SOACMapper
          { mapOnSOACSubExp = pure . substituteNames subst,
            mapOnSOACLambda = pure . substituteNames subst,
            mapOnSOACExtLambda = pure . substituteNames subst,
            mapOnSOACVName = pure . substituteNames subst
          }

instance (ASTRep rep) => Rename (SOAC rep) where
  rename = mapSOACM renamer
    where
      renamer = SOACMapper rename rename rename rename

-- | The type of a SOAC.
soacType :: (Typed (LParamInfo rep)) => SOAC rep -> [ExtType]
soacType (JVP shape _ _ lam) =
  staticShapes $
    lambdaReturnType lam
      ++ map (`arrayOfShape` shape) (lambdaReturnType lam)
soacType (VJP shape _ _ lam) =
  staticShapes $ lambdaReturnType lam ++ map ((`arrayOfShape` shape) . paramType) (lambdaParams lam)
soacType (WithVJP _ lam _) =
  staticShapes $ lambdaReturnType lam
soacType (Stream outersize _ accs lam) =
  staticShapes $ map (substNamesInType substs) rtp
  where
    nms = map paramName $ take (1 + length accs) params
    substs = M.fromList $ zip nms (outersize : accs)
    Lambda params rtp _ = lam
soacType (Hist _ _ ops _bucket_fun) = staticShapes $ do
  op <- ops
  map (`arrayOfShape` histShape op) (lambdaReturnType $ histOp op)
soacType (Screma w _arrs form) =
  staticShapes $ scremaType w form
soacType (FlatMap w _ lam) =
  [ Prim int64,
    arrayOfRow (Prim int64) (Free w),
    arrayOfRow (Prim Bool) (Ext 0),
    arrayOfRow (Prim int64) (Free w)
  ]
    ++ map onValueRet (drop 1 (lambdaReturnType lam))
  where
    onValueRet t
      -- An irregular result is concatenated, so its outer size becomes the
      -- total size @m@.
      | flatMapNonuniform t = t `setOuterSize` Ext 0
      -- A regular result is merely collected, one per input element.
      | otherwise = t `arrayOfRow` Free w

-- | Is this the type of an irregular result of a 'FlatMap' lambda - one that is
-- concatenated with the results of the other iterations, rather than merely
-- collected? These are exactly the results whose outermost size is the
-- existential size returned by the lambda.
flatMapNonuniform :: ExtType -> Bool
flatMapNonuniform t =
  case shapeDims $ arrayShape t of
    Ext 0 : _ -> True
    _ -> False

-- | The element types of the irregular (concatenated) arrays produced by a
-- 'FlatMap' lambda, with the existential outer dimension stripped. The
-- remaining dimensions are never existential.
flatMapRowTypes :: ExtLambda rep -> [Type]
flatMapRowTypes lam =
  fromMaybe (error "flatMapRowTypes: existential inner dimension.") $
    mapM (hasStaticShape . rowType) $
      filter flatMapNonuniform $
        drop 1 (lambdaReturnType lam)

-- | Split a list with one element per result of a 'FlatMap' into its metadata
-- results - the size, the shape array, the flag array, and the offset array -
-- and its value results.
flatMapSplitMeta :: [a] -> ((a, a, a, a), [a])
flatMapSplitMeta (m : shape : flags : offset : vals) =
  ((m, shape, flags, offset), vals)
flatMapSplitMeta _ =
  error "flatMapSplitMeta: too few results."

-- | Split a list with one element per value result of a 'FlatMap' lambda into
-- the irregular and the regular parts.
flatMapSplitValues :: ExtLambda rep -> [a] -> ([a], [a])
flatMapSplitValues lam =
  partitionEithers . zipWith f (drop 1 (lambdaReturnType lam))
  where
    f t x = if flatMapNonuniform t then Left x else Right x

-- | The types of the regular results of a 'FlatMap' lambda - the ones that are
-- collected rather than concatenated. These never have existential sizes.
flatMapUniformTypes :: ExtLambda rep -> [Type]
flatMapUniformTypes lam =
  fromMaybe (error "flatMapUniformTypes: existential size.") $
    mapM hasStaticShape $
      filter (not . flatMapNonuniform) $
        drop 1 (lambdaReturnType lam)

-- | The aliases of the map results that a Screma passes to its post lambda,
-- in terms of the map lambda's parameters and free variables.
mapResultAliases :: (Aliased rep) => ScremaForm rep -> [Names]
mapResultAliases (ScremaForm map_lam scans reds _) =
  map (`namesSubtract` boundInBody (lambdaBody map_lam))
    . drop (scanResults scans + redResults reds)
    $ bodyAliases (lambdaBody map_lam)

-- | What the post lambda of a Screma consumes, in terms of the map lambda's
-- parameters and free variables.
consumedByPostLambda :: (Aliased rep) => ScremaForm rep -> Names
consumedByPostLambda form@(ScremaForm _ scans _ post_lam) =
  foldMap snd . filter ((`nameIn` consumedByLambda post_lam) . fst) $
    zip post_map_param_names (mapResultAliases form)
  where
    post_map_param_names =
      map paramName $ drop (scanResults scans) $ lambdaParams post_lam

instance TypedOp SOAC where
  opType = pure . soacType

instance AliasedOp SOAC where
  opAliases = map (const mempty) . soacType

  consumedInOp JVP {} = mempty
  consumedInOp VJP {} = mempty
  consumedInOp WithVJP {} = mempty
  consumedInOp FlatMap {} = mempty
  -- The operands to scan and reduce functions are always considered fresh, and
  -- so are the scan results passed to the post lambda.
  consumedInOp (Screma _ arrs form@(ScremaForm map_lam _ _ _)) =
    mapNames consumedArray $ consumedByLambda map_lam <> consumedByPostLambda form
    where
      consumedArray v = fromMaybe v $ lookup v params_to_arrs

      params_to_arrs = zip (map paramName $ lambdaParams map_lam) arrs
  consumedInOp (Stream _ arrs accs lam) =
    namesFromList $ subExpVars $ map consumedArray $ namesToList $ consumedByLambda lam
    where
      consumedArray v = fromMaybe (Var v) $ lookup v paramsToInput
      -- Drop the chunk parameter, which cannot alias anything.
      paramsToInput =
        zip (map paramName $ drop 1 $ lambdaParams lam) (accs ++ map Var arrs)
  consumedInOp (Hist _ _ ops _) =
    namesFromList $ concatMap histDest ops

mapHistOp ::
  (Lambda frep -> Lambda trep) ->
  HistOp frep ->
  HistOp trep
mapHistOp f (HistOp w rf dests nes lam) =
  HistOp w rf dests nes $ f lam

instance CanBeAliased SOAC where
  addOpAliases aliases (JVP shape args vec lam) =
    JVP shape args vec (Alias.analyseLambda aliases lam)
  addOpAliases aliases (VJP shape args vec lam) =
    VJP shape args vec (Alias.analyseLambda aliases lam)
  addOpAliases aliases (WithVJP args lam lam_adj) =
    WithVJP
      args
      (Alias.analyseLambda aliases lam)
      (Alias.analyseLambda aliases lam_adj)
  addOpAliases aliases (FlatMap w arrs lam) =
    FlatMap w arrs $ Alias.analyseLambda aliases lam
  addOpAliases aliases (Stream size arr accs lam) =
    Stream size arr accs $ Alias.analyseLambda aliases lam
  addOpAliases aliases (Hist w arrs ops bucket_fun) =
    Hist
      w
      arrs
      (map (mapHistOp (Alias.analyseLambda aliases)) ops)
      (Alias.analyseLambda aliases bucket_fun)
  addOpAliases aliases (Screma w arrs (ScremaForm map_lam scans reds post_lam)) =
    Screma w arrs $
      ScremaForm
        (Alias.analyseLambda aliases map_lam)
        (map onScan scans)
        (map onRed reds)
        (Alias.analyseLambda aliases post_lam)
    where
      onRed red = red {redLambda = Alias.analyseLambda aliases $ redLambda red}
      onScan scan = scan {scanLambda = Alias.analyseLambda aliases $ scanLambda scan}

instance IsOp SOAC where
  safeOp _ = False
  cheapOp _ = False
  opDependencies (Stream w arrs accs lam) =
    let accs_deps = map depsOf' accs
        arrs_deps = depsOfArrays w arrs
     in lambdaDependencies mempty lam (arrs_deps <> accs_deps)
  opDependencies (Hist w arrs ops lam) =
    let bucket_fun_deps' = lambdaDependencies mempty lam (depsOfArrays w arrs)
        -- Bucket function results are indices followed by values.
        -- Reshape this to align with list of histogram operations.
        ranks = map (shapeRank . histShape) ops
        value_lengths = map (length . histNeutral) ops
        (indices, values) = splitAt (sum ranks) bucket_fun_deps'
        bucket_fun_deps =
          zipWith
            concatIndicesToEachValue
            (chunks ranks indices)
            (chunks value_lengths values)
     in mconcat $ zipWith (zipWith (<>)) bucket_fun_deps (map depsOfHistOp ops)
    where
      depsOfHistOp (HistOp dest_shape rf dests nes op) =
        let shape_deps = depsOfShape dest_shape
            in_deps = map (\vn -> oneName vn <> shape_deps <> depsOf' rf) dests
         in reductionDependencies mempty op nes in_deps
      -- A histogram operation may use the same index for multiple values.
      concatIndicesToEachValue is vs =
        let is_flat = mconcat is
         in map (is_flat <>) vs
  opDependencies (JVP _ args vec lam) =
    mconcat $
      replicate 2 $
        lambdaDependencies mempty lam $
          zipWith (<>) (map depsOf' args) (map depsOf' vec)
  opDependencies (VJP _ args vec lam) =
    lambdaDependencies
      mempty
      lam
      (zipWith (<>) (map depsOf' args) (map depsOf' vec))
      <> map (const $ freeIn args <> freeIn lam) (lambdaParams lam)
  -- AD uses lam_adj in place of the derivative of lam, so the results also
  -- depend on the free variables of lam_adj.
  opDependencies (WithVJP args lam lam_adj) =
    map (<> freeIn lam_adj) $ lambdaDependencies mempty lam (map depsOf' args)
  opDependencies (FlatMap w arrs lam) =
    -- FIXME: this is strictly speaking not accurate, although it will not cause
    -- trouble anytime soon.
    replicate 4 mempty
      ++ drop 1 (lambdaDependencies mempty lam (depsOfArrays w arrs))
  opDependencies (Screma w arrs (ScremaForm map_lam scans reds post_lam)) =
    let (scans_in, reds_in, map_deps) =
          splitAt3 (scanResults scans) (redResults reds) $
            lambdaDependencies mempty map_lam (depsOfArrays w arrs)
        scans_deps =
          concatMap depsOfScan (zip scans $ chunks (scanSizes scans) scans_in)
        reds_deps =
          concatMap depsOfRed (zip reds $ chunks (redSizes reds) reds_in)
     in reds_deps <> lambdaDependencies mempty post_lam (scans_deps <> map_deps)
    where
      depsOfScan (Scan lam nes, deps_in) =
        reductionDependencies mempty lam nes deps_in
      depsOfRed (Reduce _ lam nes, deps_in) =
        reductionDependencies mempty lam nes deps_in

substNamesInType :: M.Map VName SubExp -> Type -> Type
substNamesInType _ t@Prim {} = t
substNamesInType _ t@Acc {} = t
substNamesInType _ (Mem space) = Mem space
substNamesInType subs (Array btp shp o) =
  let shp' = Shape $ map (substNamesInSubExp subs) (shapeDims shp)
   in Array btp shp' o

substNamesInSubExp :: M.Map VName SubExp -> SubExp -> SubExp
substNamesInSubExp _ e@(Constant _) = e
substNamesInSubExp subs (Var idd) =
  M.findWithDefault (Var idd) idd subs

instance CanBeWise SOAC where
  addOpWisdom = runIdentity . mapSOACM (SOACMapper pure (pure . informLambda) (pure . informLambda) pure)

instance (RepTypes rep) => ST.IndexOp (SOAC rep) where
  indexOp vtable k soac [i] = do
    (lam, se, arr_params, arrs) <- lambdaAndSubExp soac
    let arr_indexes = M.fromList $ catMaybes $ zipWith arrIndex arr_params arrs
        arr_indexes' = foldl expandPrimExpTable arr_indexes $ bodyStms $ lambdaBody lam
    case se of
      SubExpRes _ (Var v) -> uncurry (flip ST.Indexed) <$> M.lookup v arr_indexes'
      _ -> Nothing
    where
      -- With an identity post-lambda, map result k is result k of the map lambda.
      lambdaAndSubExp (Screma _ arrs (ScremaForm map_lam scans reds post_lam)) = do
        guard $ isIdentityLambda post_lam
        guard $ k >= scanResults scans + redResults reds
        se <- maybeNth k $ bodyResult $ lambdaBody map_lam
        pure (map_lam, se, lambdaParams map_lam, arrs)
      lambdaAndSubExp _ =
        Nothing

      arrIndex p arr = do
        guard $ primType $ paramType p
        ST.Indexed cs pe <- ST.index' arr [i] vtable
        pure (paramName p, (pe, cs))

      expandPrimExpTable table stm
        | [v] <- patNames $ stmPat stm,
          Just (pe, cs) <-
            runWriterT $ primExpFromExp (asPrimExp table) $ stmExp stm,
          all (`ST.elem` vtable) (unCerts $ stmCerts stm) =
            M.insert v (pe, stmCerts stm <> cs) table
        | otherwise =
            table

      asPrimExp table v
        | Just (e, cs) <- M.lookup v table = tell cs >> pure e
        | Just (Prim pt) <- ST.lookupType v vtable =
            pure $ LeafExp v pt
        | otherwise = lift Nothing
  indexOp _ _ _ _ = Nothing

-- | Type-check a SOAC.
typeCheckSOAC :: (TC.Checkable rep) => SOAC (Aliases rep) -> TC.TypeM rep ()
typeCheckSOAC (VJP shape args vec lam) = do
  mapM_ (TC.require $ Prim int64) shape
  args' <- mapM TC.checkArg args
  TC.checkLambda lam $ map TC.noArgAliases args'
  vec_ts <- mapM TC.checkSubExp vec
  unless (vec_ts == map (`arrayOfShape` shape) (lambdaReturnType lam)) $
    TC.bad . TC.TypeError . docText $
      "Return type"
        </> PP.indent 2 (pretty (lambdaReturnType lam))
        </> "inconsistent with type of seed vector"
        </> PP.indent 2 (pretty vec_ts)
        </> "with shape"
        </> PP.indent 2 (pretty shape)
typeCheckSOAC (JVP shape args vec lam) = do
  mapM_ (TC.require $ Prim int64) shape
  args' <- mapM TC.checkArg args
  TC.checkLambda lam $ map TC.noArgAliases args'
  vec_ts <- mapM TC.checkSubExp vec
  unless (vec_ts == map ((`arrayOfShape` shape) . TC.argType) args') $
    TC.bad . TC.TypeError . docText $
      "Parameter type"
        </> PP.indent 2 (pretty $ map TC.argType args')
        </> "does not match type of seed vector"
        </> PP.indent 2 (pretty vec_ts)
        </> "with shape"
        </> PP.indent 2 (pretty shape)
typeCheckSOAC (WithVJP args lam lam_adj) = do
  args' <- mapM TC.checkArg args
  TC.checkLambda lam $ map TC.noArgAliases args'
  TC.checkLambda lam_adj $
    map (,mempty) (lambdaReturnType lam <> lambdaReturnType lam)
  unless (lambdaReturnType lam_adj == map TC.argType args') $
    TC.bad . TC.TypeError . docText $
      "Adjoint lambda return type"
        </> PP.indent 2 (pretty $ lambdaReturnType lam_adj)
        </> "does not match type of arguments"
        </> PP.indent 2 (pretty $ map TC.argType args')
typeCheckSOAC (FlatMap w arrs lam) = do
  TC.require (Prim int64) w
  arrs' <- TC.checkSOACArrayArgs w arrs
  TC.checkExtLambda lam arrs'
typeCheckSOAC (Stream size arrexps accexps lam) = do
  TC.require (Prim int64) size
  accargs <- mapM TC.checkArg accexps
  arrargs <- mapM lookupType arrexps
  _ <- TC.checkSOACArrayArgs size arrexps
  chunk <- case lambdaParams lam of
    chunk : _ -> pure chunk
    [] -> TC.bad $ TC.TypeError "Stream lambda without parameters."
  let asArg t = (t, mempty)
      lamarrs' = map (`setOuterSize` Var (paramName chunk)) arrargs
      acc_len = length accexps
      lamrtp = take acc_len $ lambdaReturnType lam
  unless (map TC.argType accargs == lamrtp) $
    TC.bad . TC.TypeError $
      "Stream with inconsistent accumulator type in lambda."
  -- just get the dflow of lambda on the fakearg, which does not alias
  -- arr, so we can later check that aliases of arr are not used inside lam.
  let fake_lamarrs' = map asArg lamarrs'
  TC.checkLambda lam $ asArg (Prim int64) : accargs ++ fake_lamarrs'
typeCheckSOAC (Hist w arrs ops bucket_fun) = do
  TC.require (Prim int64) w

  -- Check the operators.
  forM_ ops $ \(HistOp dest_shape rf dests nes op) -> do
    nes' <- mapM TC.checkArg nes
    mapM_ (TC.require (Prim int64)) dest_shape
    TC.require (Prim int64) rf

    -- Operator type must match the type of neutral elements.
    TC.checkLambda op $ map TC.noArgAliases $ nes' ++ nes'
    let nes_t = map TC.argType nes'
    unless (nes_t == lambdaReturnType op) $
      TC.bad . TC.TypeError $
        "Operator has return type "
          <> prettyTuple (lambdaReturnType op)
          <> " but neutral element has type "
          <> prettyTuple nes_t

    -- Arrays must have proper type.
    forM_ (zip nes_t dests) $ \(t, dest) -> do
      TC.requireI (t `arrayOfShape` dest_shape) dest
      TC.consume =<< TC.lookupAliases dest

  -- Types of input arrays must equal parameter types for bucket function.
  img' <- TC.checkSOACArrayArgs w arrs
  TC.checkLambda bucket_fun img'

  -- Return type of bucket function must be an index for each
  -- operation followed by the values to write.
  nes_ts <- concat <$> mapM (mapM subExpType . histNeutral) ops
  let bucket_ret_t =
        concatMap ((`replicate` Prim int64) . shapeRank . histShape) ops
          ++ nes_ts
  unless (bucket_ret_t == lambdaReturnType bucket_fun) $
    TC.bad . TC.TypeError $
      "Bucket function has return type "
        <> prettyTuple (lambdaReturnType bucket_fun)
        <> " but should have type "
        <> prettyTuple bucket_ret_t
typeCheckSOAC (Screma w arrs form@(ScremaForm map_lam scans reds post_lam)) = do
  TC.require (Prim int64) w
  arrs' <- TC.checkSOACArrayArgs w arrs
  let map_params = map paramName $ lambdaParams map_lam
      post_map_params = drop (scanResults scans) $ lambdaParams post_lam
      map_res_als = mapResultAliases form

  -- Like the map lambda, the post lambda may consume only what derives from
  -- the map lambda's parameters.
  forM_ (zip post_map_params map_res_als) $ \(p, als) ->
    when (paramName p `nameIn` consumedByLambda post_lam) $
      case namesToList $ als `namesSubtract` namesFromList map_params of
        v : _ ->
          TC.bad . TC.TypeError $
            "Post-lambda consumes "
              <> prettyText (paramName p)
              <> ", which aliases "
              <> prettyText v
              <> ", which is not a parameter of the pre-lambda."
        [] -> pure ()

  -- The map lambda consumes those parameters that are passed on to the
  -- post-lambda and then consumed there.
  let passed_consumed = consumedByPostLambda form
  TC.checkLambdaConsuming passed_consumed map_lam arrs'
  scan_nes' <- concat <$> mapM typeCheckScan scans
  red_nes' <- concat <$> mapM typeCheckReduce reds
  let map_lam_ts = lambdaReturnType map_lam
  unless
    ( take (length scan_nes' + length red_nes') map_lam_ts
        == map TC.argType (scan_nes' ++ red_nes')
    )
    . TC.bad
    . TC.TypeError
    $ "Pre-lambda function return type "
      <> prettyTuple map_lam_ts
      <> " wrong for given scan and reduction functions."
  let (scan_ts, _, map_ts) =
        splitAt3 (length scan_nes') (length red_nes') map_lam_ts
      arrAliases v =
        maybe (TC.lookupAliases v) (pure . snd) . lookup v $ zip map_params arrs'

  -- A consumed parameter of the post lambda may not alias another parameter.
  let map_res_body_als =
        drop
          (scanResults scans + redResults reds)
          (bodyAliases $ lambdaBody map_lam)
      consumed_in_post = consumedByLambda post_lam
  forM_ (zip3 [0 :: Int ..] post_map_params map_res_body_als) $ \(i, p, als) ->
    when (paramName p `nameIn` consumed_in_post) $
      TC.noOtherArgAliases
        als
        [als' | (j, als') <- zip [0 ..] map_res_body_als, j /= i]

  map_args <- forM (zip map_ts map_res_als) $ \(t, als) ->
    (t,) . mconcat <$> mapM arrAliases (namesToList $ als `namesSubtract` passed_consumed)
  TC.checkLambda post_lam $ map (,mempty) scan_ts <> map_args

  when (null scans && not (isIdentityLambda post_lam)) $
    TC.bad $
      TC.TypeError "Screma has post-lambda but no scan operations."

typeCheckScan :: (TC.Checkable rep) => Scan (Aliases rep) -> TC.TypeM rep [(Type, Names)]
typeCheckScan (Scan scan_lam scan_nes) = do
  scan_nes' <- mapM TC.checkArg scan_nes
  let scan_t = map TC.argType scan_nes'
  TC.checkLambda scan_lam $ map TC.noArgAliases $ scan_nes' ++ scan_nes'
  unless (scan_t == lambdaReturnType scan_lam) $
    TC.bad . TC.TypeError $
      "Scan function returns type "
        <> prettyTuple (lambdaReturnType scan_lam)
        <> " but neutral element has type "
        <> prettyTuple scan_t
  pure scan_nes'

typeCheckReduce :: (TC.Checkable rep) => Reduce (Aliases rep) -> TC.TypeM rep [(Type, Names)]
typeCheckReduce (Reduce _ red_lam red_nes) = do
  red_nes' <- mapM TC.checkArg red_nes
  let red_t = map TC.argType red_nes'
  TC.checkLambda red_lam $ map TC.noArgAliases $ red_nes' ++ red_nes'
  unless (red_t == lambdaReturnType red_lam) $
    TC.bad . TC.TypeError $
      "Reduce function returns type "
        <> prettyTuple (lambdaReturnType red_lam)
        <> " but neutral element has type "
        <> prettyTuple red_t
  pure red_nes'

instance RephraseOp SOAC where
  rephraseInOp r (VJP shape args vec lam) =
    VJP shape args vec <$> rephraseLambda r lam
  rephraseInOp r (JVP shape args vec lam) =
    JVP shape args vec <$> rephraseLambda r lam
  rephraseInOp r (WithVJP args lam lam_adj) =
    WithVJP args <$> rephraseLambda r lam <*> rephraseLambda r lam_adj
  rephraseInOp r (FlatMap w arrs lam) =
    FlatMap w arrs <$> rephraseLambda r lam
  rephraseInOp r (Stream w arrs acc lam) =
    Stream w arrs acc <$> rephraseLambda r lam
  rephraseInOp r (Hist w arrs ops lam) =
    Hist w arrs <$> mapM onOp ops <*> rephraseLambda r lam
    where
      onOp (HistOp dest_shape rf dests nes op) =
        HistOp dest_shape rf dests nes <$> rephraseLambda r op
  rephraseInOp r (Screma w arrs (ScremaForm lam scans red post_lam)) =
    Screma w arrs
      <$> ( ScremaForm
              <$> rephraseLambda r lam
              <*> mapM (rephraseScan r) scans
              <*> mapM (rephraseRed r) red
              <*> rephraseLambda r post_lam
          )

rephraseRed :: (Monad m) => Rephraser m from to -> Reduce from -> m (Reduce to)
rephraseRed r (Reduce comm op nes) =
  Reduce comm <$> rephraseLambda r op <*> pure nes

rephraseScan :: (Monad m) => Rephraser m from to -> Scan from -> m (Scan to)
rephraseScan r (Scan op nes) =
  Scan <$> rephraseLambda r op <*> pure nes

instance (OpMetrics (Op rep)) => OpMetrics (SOAC rep) where
  opMetrics (VJP _ _ _ lam) =
    inside "VJP" $ lambdaMetrics lam
  opMetrics (JVP _ _ _ lam) =
    inside "JVP" $ lambdaMetrics lam
  opMetrics (WithVJP _ lam lam_adj) = do
    inside "WithVJP" $ lambdaMetrics lam
    inside "WithVJP" $ lambdaMetrics lam_adj
  opMetrics (FlatMap _ _ lam) = do
    inside "FlatMap" $ lambdaMetrics lam
  opMetrics (Stream _ _ _ lam) =
    inside "Stream" $ lambdaMetrics lam
  opMetrics (Hist _ _ ops bucket_fun) =
    inside "Hist" $ mapM_ (lambdaMetrics . histOp) ops >> lambdaMetrics bucket_fun
  opMetrics (Screma _ _ (ScremaForm map_lam scans reds post_lam)) =
    inside "Screma" $ do
      lambdaMetrics map_lam
      mapM_ (lambdaMetrics . scanLambda) scans
      mapM_ (lambdaMetrics . redLambda) reds
      lambdaMetrics post_lam

instance (PrettyRep rep) => PP.Pretty (SOAC rep) where
  pretty (VJP shape args vec lam) =
    "vjp"
      <> parens
        ( PP.align $
            pretty shape
              <> comma </> PP.braces (commasep $ map pretty args)
              <> comma </> PP.braces (commasep $ map pretty vec)
              <> comma </> pretty lam
        )
  pretty (JVP shape args vec lam) =
    "jvp"
      <> parens
        ( PP.align $
            pretty shape
              <> comma </> PP.braces (commasep $ map pretty args)
              <> comma </> PP.braces (commasep $ map pretty vec)
              <> comma </> pretty lam
        )
  pretty (WithVJP args lam lam_adj) =
    "with_vjp"
      <> parens
        ( PP.align $
            PP.braces (commasep $ map pretty args)
              <> comma </> pretty lam
              <> comma </> pretty lam_adj
        )
  pretty (FlatMap w arrs lam) =
    "flatmap"
      <> (parens . align)
        ( pretty w
            <> comma </> ppTuple' (map pretty arrs)
            <> comma </> pretty lam
        )
  pretty (Stream size arrs acc lam) =
    ppStream size arrs acc lam
  pretty (Hist w arrs ops bucket_fun) =
    ppHist w arrs ops bucket_fun
  pretty (Screma w arrs screma)
    | Just map_lam <- isMapSOAC screma =
        "map"
          <> (parens . align)
            ( pretty w
                <> comma </> ppTuple' (map pretty arrs)
                <> comma </> pretty map_lam
                <> comma </> pretty (scremaPostLambda screma)
            )
    | Just (reds, map_lam) <- isRedomapSOAC screma =
        "redomap"
          <> (parens . align)
            ( pretty w
                <> comma </> ppTuple' (map pretty arrs)
                <> comma </> pretty map_lam
                <> comma
                  </> PP.braces (mconcat $ intersperse (comma <> PP.line) $ map pretty reds)
                <> comma </> pretty (scremaPostLambda screma)
            )
    | Just (post_lam, scans, map_lam) <- isMaposcanomapSOAC screma =
        "scanomap"
          <> (parens . align)
            ( pretty w
                <> comma </> ppTuple' (map pretty arrs)
                <> comma </> pretty map_lam
                <> comma
                  </> PP.braces
                    (mconcat $ intersperse (comma <> PP.line) $ map pretty scans)
                <> comma </> pretty post_lam
            )
  pretty (Screma w arrs form) = ppScrema w arrs form

-- | Prettyprint the given Screma.
ppScrema ::
  (PrettyRep rep, Pretty inp) => SubExp -> [inp] -> ScremaForm rep -> Doc ann
ppScrema w arrs (ScremaForm map_lam scans reds post_lam) =
  "screma"
    <> (parens . align)
      ( pretty w
          <> comma </> ppTuple' (map pretty arrs)
          <> comma </> pretty map_lam
          <> comma
            </> PP.braces (mconcat $ intersperse (comma <> PP.line) $ map pretty scans)
          <> comma
            </> PP.braces (mconcat $ intersperse (comma <> PP.line) $ map pretty reds)
          <> comma </> pretty post_lam
      )

-- | Prettyprint the given Stream.
ppStream ::
  (PrettyRep rep, Pretty inp) => SubExp -> [inp] -> [SubExp] -> Lambda rep -> Doc ann
ppStream size arrs acc lam =
  "streamSeq"
    <> (parens . align)
      ( pretty size
          <> comma
            </> ppTuple' (map pretty arrs)
          <> comma
            </> ppTuple' (map pretty acc)
          <> comma
            </> pretty lam
      )

instance (PrettyRep rep) => Pretty (Scan rep) where
  pretty (Scan scan_lam scan_nes) =
    pretty scan_lam <> comma </> PP.braces (commasep $ map pretty scan_nes)

ppComm :: Commutativity -> Doc ann
ppComm Noncommutative = mempty
ppComm Commutative = "commutative "

instance (PrettyRep rep) => Pretty (Reduce rep) where
  pretty (Reduce comm red_lam red_nes) =
    ppComm comm
      <> pretty red_lam
      <> comma
        </> PP.braces (commasep $ map pretty red_nes)

-- | Prettyprint the given histogram operation.
ppHist ::
  (PrettyRep rep, Pretty inp) =>
  SubExp ->
  [inp] ->
  [HistOp rep] ->
  Lambda rep ->
  Doc ann
ppHist w arrs ops bucket_fun =
  "hist"
    <> (parens . align)
      ( pretty w
          <> comma
            </> ppTuple' (map pretty arrs)
          <> comma
            </> PP.braces (mconcat $ intersperse (comma <> PP.line) $ map ppOp ops)
          <> comma
            </> pretty bucket_fun
      )
  where
    ppOp (HistOp dest_w rf dests nes op) =
      pretty dest_w
        <> comma
          <+> pretty rf
        <> comma
          <+> PP.braces (commasep $ map pretty dests)
        <> comma
          </> ppTuple' (map pretty nes)
        <> comma
          </> pretty op

instance (PrettyRep rep) => PP.Pretty (ScremaForm rep) where
  pretty (ScremaForm pre_lam scans reds post_lam) =
    "screma"
      <> (parens . align)
        ( pretty pre_lam
            <> comma
              </> PP.braces (mconcat $ intersperse (comma <> PP.line) $ map pretty scans)
            <> comma
              </> PP.braces (mconcat $ intersperse (comma <> PP.line) $ map pretty reds)
            <> comma </> pretty post_lam
        )
