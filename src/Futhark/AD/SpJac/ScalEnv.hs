{-# LANGUAGE Strict #-}

-- | This module contains the definition of the Scalar Environment,
--     i.e., used by analysis to expand scalar expressions, for
--     tracking iotas, etc.
module Futhark.AD.SpJac.ScalEnv
  ( ScalEnv(..), fresh_scal_env )
  where

import Futhark.IR.SOACS hiding (SOAC (..))

data ScalEnv = ScalEnv
  { bdy_res     :: [SubExp]
  } deriving Show

fresh_scal_env :: ScalEnv
fresh_scal_env = ScalEnv []
