module Futhark.Optimise.ArrayLayout
  ( optimiseArrayLayoutGPU,
    optimiseArrayLayoutMC,
  )
where

import Control.Monad.State.Strict
import Futhark.Analysis.AccessPattern (Analyse, analyseFunction)
import Futhark.Analysis.PrimExp.Table (primExpTable)
import Futhark.Builder
import Futhark.IR
import Futhark.IR.GPU (GPU)
import Futhark.IR.MC (MC)
import Futhark.Optimise.ArrayLayout.Layout (layoutTableFromIndexTable)
import Futhark.Optimise.ArrayLayout.Transform (Transform, transformStms)
import Futhark.Pass

optimiseArrayLayout :: (Analyse rep, Transform rep, BuilderOps rep) => String -> Pass rep rep
optimiseArrayLayout s =
  Pass
    ("optimise array layout " <> s)
    "Transform array layout for locality optimisations."
    $ intraproceduralTransformationWithConsts pure onFun
  where
    -- The tables must be constructed separately for each function, because names
    -- are not necessarily unique across functions.
    onFun consts fundef = do
      let consts_scope = scopeOf consts
          -- Analyse the function
          index_table = analyseFunction fundef
          -- Compute primExps for all variables
          table = primExpTable consts_scope fundef
          -- Compute permutations to achieve coalescence for all arrays
          permutation_table = layoutTableFromIndexTable table index_table
          scope = consts_scope <> scopeOfFParams (funDefParams fundef)
          body = funDefBody fundef
      -- Insert permutations in the AST
      stms <-
        fmap fst . modifyNameSource . runState $
          runBuilderT (transformStms permutation_table mempty $ bodyStms body) scope
      pure fundef {funDefBody = body {bodyStms = stms}}

-- | The optimisation performed on the GPU representation.
optimiseArrayLayoutGPU :: Pass GPU GPU
optimiseArrayLayoutGPU = optimiseArrayLayout "gpu"

-- | The optimisation performed on the MC representation.
optimiseArrayLayoutMC :: Pass MC MC
optimiseArrayLayoutMC = optimiseArrayLayout "mc"
