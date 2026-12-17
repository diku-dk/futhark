{-# LANGUAGE TypeFamilies #-}

-- | reformulate the code to compute sparse Jacobian/Hessians
--     by statically analysing the dependencies and generating
--     code that uses a hopefully smaller number of jvp and vjp calls.
module Futhark.AD.SpJac.SpJacM
  ( SpJacEnv(..)
  , SpJacM
  , runSpJacM
  , rollbackAlgEnv
  ) where

import Control.Monad.Reader
import Control.Monad.State hiding (state)
import Futhark.Builder
import Futhark.IR.SOACS
import Futhark.Tools
import Futhark.SoP.Monad (AlgEnv (..), MonadSoP (..))
import Futhark.SoP.ComplexSym.Symbol(Symbol (..))
import Futhark.SoP.ComplexSym.Property qualified as P

----------------------------------------
--- SoP ---
----------------------------------------

data SpJacEnv = SpJacEnv
  { vNameSource :: VNameSource,
    algEnv :: AlgEnv Symbol (PrimExp VName) (P.Property Symbol)
  }

newtype SpJacM a = SpJacM (ReaderT (Scope SOACS) (State SpJacEnv) a)
  deriving
    ( Monad,
      Applicative,
      Functor,
      MonadState SpJacEnv,
      HasScope SOACS,
      LocalScope SOACS
    )

instance MonadFreshNames SpJacM where
  getNameSource = gets vNameSource
  putNameSource source = modify (\env -> env {vNameSource = source})

instance MonadSoP Symbol (PrimExp VName) (P.Property Symbol) SpJacM where
  getUntrans = gets (untrans . algEnv)
  getRanges = gets (ranges . algEnv)
  getEquivs = gets (equivs . algEnv)
  modifyEnv f = modify $ \env -> env {algEnv = f $ algEnv env}
  getProperties = gets (properties . algEnv)
  getPreds = gets (preds . algEnv)
  getDropped = gets (dropped . algEnv)

runSpJacM :: (MonadFreshNames m) => Scope SOACS -> SpJacEnv -> SpJacM a -> m a
runSpJacM scope env (SpJacM a) = modifyNameSource $ \src ->
  let state = runReaderT a scope
      (x, newEnv) = runState state (env {vNameSource = src})
   in (x, vNameSource newEnv)

rollbackAlgEnv :: SpJacM a -> SpJacM a
rollbackAlgEnv computation = do
  alg <- gets algEnv
  res <- computation
  modify (\env -> env {algEnv = alg})
  pure res
