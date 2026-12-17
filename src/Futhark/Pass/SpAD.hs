{-# LANGUAGE TypeFamilies #-}

-- | reformulate the code to compute sparse Jacobian/Hessians
--     by statically analysing the dependencies and generating
--     code that uses a hopefully smaller number of jvp and vjp calls.
module Futhark.Pass.SpAD (applySpAD) where

import Control.Monad
import Control.Monad.Reader
import Futhark.Builder
import Futhark.IR.SOACS
import Futhark.IR.SOACS.Simplify (simplifyLambda)
import Futhark.Pass
import Futhark.AD.SpJac.ScalEnv(ScalEnv(..), fresh_scal_env)
import Futhark.AD.SpJac(runSpAD)

import Debug.Trace

applySpADonFun :: Stms SOACS -> FunDef SOACS -> PassM (FunDef SOACS)
applySpADonFun consts fun = do
  let fun_bdy = funDefBody fun
      topenv  = fresh_scal_env { bdy_res = map resSubExp $ bodyResult fun_bdy }
      scope   = scopeOf fun <> scopeOf consts
  fun_stms' <- runSpAD topenv scope $ bodyStms fun_bdy
  trace ("End Function: " ++ show (funDefName fun) ) $
    pure fun { funDefBody = (funDefBody fun) { bodyStms = fun_stms' } }

-- | The pass definition.
{-# NOINLINE applySpAD #-}
applySpAD :: Pass SOACS SOACS
applySpAD =
  Pass
    { passName = "Sparse AD computation of Jacobians/Hessians"
    , passDescription = "Static Analysis for computing the dependence set from each result to the input and, when possible, for performing all the computation of the sparse Jacobian"
    , passFunction = \ prog -> do
        trace ("\nProg before pass: "++prettyString prog++"\n") $
          intraproceduralTransformationWithConsts pure applySpADonFun prog
    }
