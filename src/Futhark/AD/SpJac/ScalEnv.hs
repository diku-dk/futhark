{-# LANGUAGE Strict #-}

-- | This module contains the definition of the Scalar Environment,
--     i.e., used by analysis to expand scalar expressions, for
--     tracking iotas, etc.
module Futhark.AD.SpJac.ScalEnv
  ( ScalEnv(..), fresh_scal_env )
  where

import Control.Monad(foldM)
import Data.List qualified as L
import Data.Map.Strict qualified as M
import Futhark.IR.SOACS hiding (SOAC (..))
import Futhark.Tools
import Futhark.SoP.SoP
import Futhark.SoP.Refine (addRel)
import Futhark.SoP.ComplexSym.Symbol qualified as Sym
import Futhark.AD.SpJac.SpJacM

---------------------------------
--- intra-IR data-structures  ---
--- recorded in symbol tables ---
---------------------------------

{--
-- | Can be used to track the current iteration space and
--     specializations through branches. It maps the iterator
--     (@VName@) to its lower-upper bound pair. For the current
--     iteration space, the lower bound should be zero because
--     for loops and maps have normalized iteration spaces.
type IterSpace :: M.Map VName (SoP Symbol, SoP Symbol)

type Range = (SoP Symbol, SoP Symbol)

data IxFn = ForAll [(VName,Range), [LMAD (SoP Symbol)]] 

type Deps :: M.Map (VName, VName) Ixfn
--}

----------------------------------------------------
--- Symbol Table datatype and Inference from Stm ---
----------------------------------------------------

-- | Helper environment used to process the asserted (in)equalities:
--   1. @assert(N > 0)@ can refine the range of @N@ in the FM monad
--   2. @assert( d<{(+) N 2}>_6509 == N+2 ) extends the @scalars@
--        table with the binding @d<{(+) N 2}>_6509 |-> N+2@.
--   In order to do so, when encountering an @assert@ statement, we
--     need to retrieve:
--       (a) the logical conjunctions denoted by a variable name, 
--           e.g., @p = p1 && p2@; these are hold in @conjTrace@
--       (b) the (in)equality associated with a variable name,
--           e.g., @p = N > 0@ ; these are hold in @compTrace@
--       (c) @ineqTab@ needs to be removed: the equalities will
--           be directly encoded in the @scalars@ env, while the
--           inequalities should be added directly to the FM monad.
data AssertEnv = AssertEnv
  { compTrace :: M.Map VName (CmpOp, SubExp, SubExp)
  , conjTrace :: M.Map VName Names
  , ineqTab   :: M.Map VName ([SoP Sym.Symbol], [SoP Sym.Symbol])
  } deriving Show

freshAssertEnv :: AssertEnv
freshAssertEnv = AssertEnv mempty mempty mempty

data ScalEnv = ScalEnv
  { bdy_res     :: [SubExp]
    -- ^ the result of the current body
  , aggressive  :: Bool
    -- ^ are scalars aggressively tracked?
    --   Sparse-Jacobian analysis might benefit by specializing the ranges
    --   of the iteration space under which scalars are computed, e.g.,
    --   `if i==0 then (0,0,1) elif i==N-1 then (n-2,n-1,n-1) else (i-1,i,i+1)` 
  , iotas       :: M.Map VName (SubExp, PrimExp VName, SoP Sym.Symbol)
    -- ^ binds the name of an iota array to its size
  , inv_iotas   :: M.Map (PrimExp VName) (VName, SubExp, SoP Sym.Symbol)
    -- ^ binds a size pexp to the name of a iota and its SubExp size
    --   ToDo: it should probably have SubExp as key, no?
  , scalars     :: M.Map VName (PrimExp VName, SoP Sym.Symbol)
    -- ^ binds the name of a scalar var to its expression
  , arrTransf   :: M.Map VName (VName, [Int])
    -- ^ Models a chain of rearrange transformations:
    --   binds the name of an array to (1) the name of its base array,
    --   and (2) the complete permutation
  , assertHelp  :: AssertEnv
  } deriving Show

fresh_scal_env :: ScalEnv
fresh_scal_env = ScalEnv [] False mempty mempty mempty mempty freshAssertEnv


-- | Each stm records the scalar expansion, iotas, and the like.
updateTopdownEnv :: ScalEnv -> Stm SOACS -> SpJacM ScalEnv
updateTopdownEnv env (Let pat aux (BasicOp (Assert (Var nm) errmsg)))
  | Just onecomp <- M.lookup nm (compTrace (assertHelp env)) =
  handleComparison onecomp
  --
  | Just nms <- M.lookup nm (conjTrace (assertHelp env)) = do
  let mkDummyStmt x = Let pat aux $ BasicOp $ Assert (Var x) errmsg
  foldM updateTopdownEnv env $ map mkDummyStmt $ namesToList nms
  --
  where
    handleComparison :: (CmpOp, SubExp, SubExp) -> SpJacM ScalEnv
    handleComparison (CmpEq ptp@(IntType _), s1, s2) =
    -- ^ s1 == s2
      case (peFromSe env ptp s2, peFromSe env ptp s1) of
        ( ((LeafExp nm _), _), (p1,sop1) ) ->
          pure $ env { scalars = M.insert nm (p1,sop1) (scalars env) }
        ( (p2,sop2), ((LeafExp nm _), _) ) ->
          pure $ env { scalars = M.insert nm (p2,sop2) (scalars env) }
        _ -> pure env
    handleComparison (CmpSlt intp, s1, s2) = do
    -- ^ s1 < s2
      let ptp = IntType intp
          (_, sop1) = peFromSe env ptp s1
          (_, sop2) = peFromSe env ptp s2
      -- here: add sop1 < sop2 to FM monad
      addRel (sop1 :<: sop2)
      pure env
{--
      success <- rollbackAlgEnv $ do
        addRel (sop1 :<: sop2)
        sop1 $<$ sop2
      pure $ if success then env else env
--}
    --
    handleComparison _ = pure env

updateTopdownEnv env (Let (Pat [PatElem pat_nm pat_tp]) _aux e) 
  | BasicOp (Iota w start stride Int64) <- e,
    start == se0 && stride == se1,
    pe_sop_w <- peFromSe env i64ptp w =
  pure $ addIota2Env env (pat_nm, w, pe_sop_w)
  | BasicOp (BinOp LogAnd s1 s2) <- e,
    nms <- getConj s1 <> getConj s2,
    not (null (namesToList nms)) = do
  let conjTrace' = M.insert pat_nm nms $ conjTrace $ assertHelp env
  pure $ env { assertHelp = (assertHelp env) { conjTrace = conjTrace' } }
  | BasicOp (CmpOp cmpop s1 s2) <- e,
    isIntComp cmpop = do
  let compTrace' = M.insert pat_nm (cmpop, s1, s2) $ compTrace $ assertHelp env
  pure $ env { assertHelp = (assertHelp env) { compTrace = compTrace' } }
  | BasicOp (BinOp bop s1 s2) <- e,
    Prim ptp@(IntType{}) <- pat_tp = do
  let (p1, sop1) = peFromSe env ptp s1
      (p2, sop2) = peFromSe env ptp s2
      pex = BinOpExp bop p1 p2
      sop = applyBinOp2SoP bop sop1 sop2
  pure $ env { scalars = M.insert pat_nm (pex,sop) (scalars env) }
  | BasicOp (UnOp unop se) <- e,
    Prim ptp@(IntType{}) <- pat_tp,
    (pe, sop) <- peFromSe env ptp se =
  pure $ env { scalars = M.insert pat_nm (UnOpExp unop pe, applyUnOp2SoP unop sop) (scalars env) }
  | BasicOp (Rearrange vnm sigma) <- e =
  pure $ addTransf2Env env pat_nm vnm sigma
  | otherwise = pure env
  where
    se0 = Constant $ IntValue $ Int64Value 0
    se1 = Constant $ IntValue $ Int64Value 1
    i64ptp = IntType Int64
    --
    applyBinOp2SoP Add{} sop1 sop2 = sop1 .+. sop2
    applyBinOp2SoP Sub{} sop1 sop2 = sop1 .-. sop2
    applyBinOp2SoP Mul{} sop1 sop2 = sop1 .*. sop2
    applyBinOp2SoP _ _ _ = vnm2SoP pat_nm
    --
    applyUnOp2SoP (Complement _) sop = int2SoP 0 .-. sop
    applyUnOp2SoP _ _ = vnm2SoP pat_nm
    --
    isIntComp (CmpEq (IntType _)) = True
    isIntComp (CmpSlt _) = True
    isIntComp (CmpSle _) = True
    isIntComp (CmpUlt _) = True
    isIntComp (CmpUle _) = True
    isIntComp _ = False
    --
    getConj (Var nm)
      | Just nms <- M.lookup nm (conjTrace (assertHelp env)) = nms
    getConj (Var nm) = oneName nm
    getConj _ = mempty
updateTopdownEnvHelper env _ =
  pure env

-------------------------------------------------------
--- Simple Utilities
-------------------------------------------------------

identityPerm :: [Int] -> Bool
identityPerm [] = True
identityPerm perm = perm == [0 .. length perm - 1]

invPerm :: [Int] -> [Int]
invPerm xs =
  map f [0..length xs-1]
  where
    f i | Just ind <- L.elemIndex i xs = ind
    f _ = error "Violation of assumed permutation semantics"

eqPEs :: PrimExp VName -> PrimExp VName -> Bool
eqPEs p1 p2 | p1 == p2 = True
eqPEs (BinOpExp bop1 pe11 pe12) ((BinOpExp bop2 pe21 pe22))
  | pe11 == pe22 && pe12 == pe21 && bop1 == bop2 = isCommBop bop1
  where
    isCommBop Add{} = True
    isCommBop Mul{} = True
    isCommBop SMax{}= True
    isCommBop SMin{}= True
    isCommBop UMin{}= True
    isCommBop UMax{}= True
    isCommBop _     = False
eqPEs _ _ = False

pe0 :: PrimExp VName
pe0 = ValueExp $ IntValue $ Int64Value 0

pe1 :: PrimExp VName
pe1 = ValueExp $ IntValue $ Int64Value 1

addPes :: PrimExp VName -> PrimExp VName -> PrimExp VName
addPes e1 e2 | e1 == pe0 = e2
addPes e1 e2 | e2 == pe0 = e1
addPes e1 e2 = BinOpExp (Add Int64 OverflowWrap) e1 e2  -- OverflowUndef

mulPes :: PrimExp VName -> PrimExp VName -> PrimExp VName
mulPes e1 e2 | e1 == pe1 = e2
mulPes e1 e2 | e2 == pe1 = e1
mulPes e1 e2 = BinOpExp (Mul Int64 OverflowWrap) e1 e2  -- OverflowUndef

minPes :: PrimExp VName -> PrimExp VName -> PrimExp VName
minPes e1 e2 | e1 == e2 = e1
minPes e1 e2 = BinOpExp (SMin Int64) e1 e2

findType :: (HasScope SOACS m) => SubExp -> m Type
findType (Constant pval) = pure $ Prim $ primValueType pval
findType (Var vnm) = lookupType vnm

findPType :: (HasScope SOACS m, Monad m) => SubExp -> m PrimType
findPType se = do
  tp <- findType se
  case tp of
    Prim ptp -> pure ptp
    _ -> error ("In findPType subexp: " ++ prettyString se ++
                " has type "++prettyString tp++", which is not PrimType")

vnm2SoP :: VName -> SoP Sym.Symbol
vnm2SoP = sym2SoP . Sym.Var

peFromSe :: ScalEnv -> PrimType -> SubExp -> (PrimExp VName, SoP Sym.Symbol)
peFromSe _ ptp@(IntType _) (Constant pv@(IntValue iv))
  | ptp == primValueType pv = (ValueExp pv, int2SoP $ valueIntegral iv) 
peFromSe _ ptp (Constant pv) =
  error ("In peFromSe: value " ++ prettyString pv ++ " is not of int type " ++ prettyString ptp)
peFromSe env ptp (Var vnm)
  | Nothing <- M.lookup vnm (scalars env) =
  (LeafExp vnm ptp, vnm2SoP vnm)
peFromSe env ptp@(IntType _) (Var vnm)
  | Just (pe, sop) <- M.lookup vnm (scalars env),
    primExpType pe == ptp =
  (pe, sop)
peFromSe _env ptp (Var vnm) =
  error ("In peFromSe: the binding of: " ++ prettyString vnm ++ " is not of int type " ++ prettyString ptp)

addIota2Env :: ScalEnv -> (VName, SubExp, (PrimExp VName, SoP Sym.Symbol)) -> ScalEnv
addIota2Env env (iotnm, w_se, (w_pe, w_sop)) =
  env { iotas     = M.insert iotnm (w_se,  w_pe, w_sop) (iotas env)
      , inv_iotas = M.insert w_pe  (iotnm, w_se, w_sop) (inv_iotas env) }

addTransf2Env :: ScalEnv -> VName -> VName -> [Int] -> ScalEnv
addTransf2Env env nm_new nm_old perm_new =
  let (nm_old', perm') =
       case M.lookup nm_old (arrTransf env) of
         Nothing  -> (nm_old, perm_new)
         Just (nm_old0, perm_old) ->
           (nm_old0, composePerms perm_new perm_old)
  in env { arrTransf = M.insert nm_new (nm_old', perm') (arrTransf env) }
  where
    composePerms :: [Int] -> [Int] -> [Int]
    composePerms prm_new prm_old = 
      map (\ i -> prm_old !! i) prm_new

