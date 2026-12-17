{-# LANGUAGE TypeFamilies #-}

-- | reformulate the code to compute sparse Jacobian/Hessians
--     by statically analysing the dependencies and generating
--     code that uses a hopefully smaller number of jvp and vjp calls.
module Futhark.AD.SpJac (runSpAD) where

import Futhark.IR.SOACS
-- import Futhark.Optimise.TileLoops.Shared
import Futhark.Pass
import Futhark.AD.SpJac.SpJacM( SpJacEnv(..), SpJacM, runSpJacM, rollbackAlgEnv )
import Futhark.AD.SpJac.ScalEnv(ScalEnv(..), fresh_scal_env)

import Debug.Trace

type Env = ScalEnv

runSpAD :: Env -> Scope SOACS -> Stms SOACS -> PassM (Stms SOACS)
runSpAD env scope stms =
  runSpJacM
    scope
    (SpJacEnv { vNameSource = mempty, algEnv = mempty })
    (fmap snd (applyOnStms env stms))

applyOnStms :: Env -> Stms SOACS -> SpJacM (ScalEnv, Stms SOACS)
applyOnStms env stms =
  trace "In SpJac: applyOnStms" $
    pure (env, stms)
