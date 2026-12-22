-- | Lambda-lifting of typed, monomorphic Futhark programs without
-- modules.  After this pass, the program will no longer contain any
-- 'LetFun's or 'Lambda's.
module Futhark.Internalise.LiftLambdas (transformProg) where

import Control.Monad.Identity
import Control.Monad.Reader
import Control.Monad.State
import Data.Bifunctor
import Data.Bitraversable
import Data.List (partition)
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Set qualified as S
import Futhark.IR.Pretty ()
import Futhark.MonadFreshNames
import Futhark.Util (nubOrd)
import Language.Futhark
import Language.Futhark.Traversals
import Language.Futhark.TypeChecker.Types (Subst (..), Substitutable (..))

data Env = Env
  { envReplace :: M.Map VName (StructType -> Exp),
    envVtable :: M.Map VName StructType
  }

initialEnv :: Env
initialEnv = Env mempty mempty

data LiftState = State
  { stateNameSource :: VNameSource,
    stateValBinds :: [ValBind],
    stateGlobal :: S.Set VName,
    -- | The transformed types of references (see 'transformRefType').
    stateRefTypes :: M.Map StructType StructType
  }

initialState :: VNameSource -> LiftState
initialState src = State src mempty (S.fromList $ M.keys intrinsics) mempty

newtype LiftM a = LiftM (ReaderT Env (State LiftState) a)
  deriving (Functor, Applicative, Monad, MonadReader Env, MonadState LiftState)

instance MonadFreshNames LiftM where
  putNameSource src = modify $ \s -> s {stateNameSource = src}
  getNameSource = gets stateNameSource

runLiftM :: VNameSource -> LiftM () -> ([ValBind], VNameSource)
runLiftM src (LiftM m) =
  let s = execState (runReaderT m initialEnv) (initialState src)
   in (reverse (stateValBinds s), stateNameSource s)

addValBind :: ValBind -> LiftM ()
addValBind vb = modify $ \s ->
  s
    { stateValBinds = vb : stateValBinds s,
      stateGlobal = foldl' (flip S.insert) (stateGlobal s) (valBindBound vb)
    }

replacing :: VName -> (StructType -> Exp) -> LiftM a -> LiftM a
replacing v e = local $ \env ->
  env {envReplace = M.insert v e $ envReplace env}

bindingParams :: [VName] -> [Pat ParamType] -> LiftM a -> LiftM a
bindingParams sizes params = local $ \env ->
  env
    { envVtable =
        M.fromList (map (second toStruct) (foldMap patternMap params) <> map (,i64) sizes)
          <> envVtable env
    }
  where
    i64 = Scalar $ Prim $ Signed Int64

bindingLetPat :: [VName] -> Pat StructType -> LiftM a -> LiftM a
bindingLetPat sizes pat = local $ \env ->
  env
    { envVtable =
        M.fromList (map (second toStruct) (patternMap pat) <> map (,i64) sizes)
          <> envVtable env
    }
  where
    i64 = Scalar $ Prim $ Signed Int64

bindingForm :: LoopFormBase Info VName -> LiftM a -> LiftM a
bindingForm (For i _) = bindingLetPat [] (Id (identName i) (identType i) mempty)
bindingForm (ForIn p _) = bindingLetPat [] p
bindingForm While {} = id

toRet :: TypeBase Size o -> TypeBase Size Freshness
toRet = second (const Nonfresh)

-- | Rename the references to the given names.
renameNames :: (ASTMappable x) => M.Map VName VName -> x -> x
renameNames substs = runIdentity . astMap mapper
  where
    mapper =
      ASTMapper
        { mapOnExp = astMap mapper,
          mapOnName = \v -> pure $ v {qualLeaf = fromMaybe (qualLeaf v) $ M.lookup (qualLeaf v) substs},
          mapOnStructType = astMap mapper,
          mapOnParamType = astMap mapper,
          mapOnResRetType = astMap mapper
        }

-- | The type of a reference to the lifted function after the parameters for the
-- free variables, meaning including instantiations of size- and type parameters
-- (this last part is easy). We need to do this because we may have renamed some
-- free variables (when we turned them into parameters in the reference type)
-- that occur in the instantiation of size parameters. Consider this example:
--
-- @
-- entry main (n: i64) =
--   let f [k] (xs: [k+n]i64) = k + length xs
--   in f (iota (n+n) :> [n+n]i64)
-- @
--
-- Here the instantiation of @f@ is @k => n@, but when we reference the lifted
-- function, we should produce the type @(n': i64) -> (xs: [n+n']i64) -> i64@
-- (note the free @n@ has been renamed) - that is, we distinguish the two @n@s,
-- even though they are the same in the type of the original reference.
instantiatedType :: S.Set VName -> S.Set VName -> StructType -> StructType -> StructType
instantiatedType params tparams orig_type decl_type =
  runIdentity $ matchDims onDims orig_type decl_type
  where
    onDims _ orig_d decl_d
      | S.disjoint (fvVars $ freeInExp decl_d) params = pure orig_d
      | otherwise =
          let inst = sizeInst decl_d orig_d
           in pure $ applySubst (fmap ExpSubst . (`M.lookup` inst)) decl_d

    sizeInst (Var v _ _) e
      | qualLeaf v `S.member` tparams = M.singleton (qualLeaf v) e
    sizeInst e1 e2 = foldMap (foldMap (uncurry sizeInst)) $ similarExps e1 e2

liftFunction :: VName -> [TypeParam] -> [Pat ParamType] -> ResRetType -> Exp -> LiftM (StructType -> Exp)
liftFunction fname tparams params (RetType dims ret) funbody = do
  -- Find free variables
  vtable <- asks envVtable
  let isFree v = (v,) <$> M.lookup v vtable
      withTypes = mapMaybe isFree . S.toList . fvVars

  let free =
        let immediate_free = withTypes $ freeInExp funbody
            sizes_in_free = foldMap (freeInType . snd) immediate_free
            sizes =
              withTypes $
                sizes_in_free
                  <> foldMap freeInPat params
                  <> freeInType ret
         in nubOrd $ immediate_free <> sizes

      -- Those parameters that correspond to sizes must come first.
      sizes_in_types =
        foldMap freeInType (toStruct ret : map snd free ++ map patternStructType params)
      isSize (v, _) = v `S.member` fvVars sizes_in_types
      (free_dims, free_nondims) = partition isSize free

      free_ts = map (second (`setMode` Nonfresh)) $ free_dims ++ free_nondims

  addValBind $
    ValBind
      { valBindName = fname,
        valBindNameLoc = mempty,
        valBindTypeParams = tparams,
        valBindParams = map mkParam free_ts ++ params,
        valBindRetDecl = Nothing,
        valBindRetType = Info (RetType dims ret),
        valBindBody = funbody,
        valBindDoc = Nothing,
        valBindAttrs = [AttrAtom (AtomName "inline") mempty],
        valBindLocation = mempty,
        valBindEntryPoint = Nothing
      }

  -- In the types of references to this function, we generate fresh names for
  -- the parameters for the free variables, in order to avoid name capture in
  -- the size-dependent type (where parameter names are visible). This is
  -- important because in references to this function, we may have instantiated
  -- a size parameter with one of those free variables.
  param_names <- mapM (newName . fst) free_ts
  let rename :: (ASTMappable x) => x -> x
      rename = renameNames $ M.fromList $ zip (map fst free_ts) param_names
      free_params = zip3 param_names (map fst free_ts) (map (rename . snd) free_ts)
      decl_type = funType (rename params) (RetType dims (rename ret))

  pure $ \orig_type ->
    let ret_type =
          RetType [] . toRet $
            instantiatedType (S.fromList param_names) (S.fromList $ map typeParamName tparams) orig_type decl_type
        fname_t = appliedType free_params ret_type
        fname_v = Var (qualName fname) (Info fname_t) mempty
     in apply fname_v free_params ret_type
  where
    mkParam (v, t) = Id v (Info (toParam Observe t)) mempty
    freeParam (p, _, t) = mkParam (p, t)

    appliedType rem_params = funType (map freeParam rem_params)

    -- A free-variable argument is substituted for its parameter in the rest of
    -- the type.
    apply f [] _ = f
    apply f ((p, v, t) : rem_params) ret_type =
      let subst :: (ASTMappable x) => x -> x
          subst = renameNames $ M.singleton p v
          rem_params' = map (\(p', v', t') -> (p', v', subst t')) rem_params
          ret_type' = subst ret_type
          arg = Var (qualName v) (Info (toStruct t)) mempty
          f' = mkApply f [(Nothing, arg)] $ AppRes (appliedType rem_params' ret_type') mempty
       in apply f' rem_params' ret_type'

-- | Transform the subexpressions of an expression, including the sizes in its
-- types, as those may refer to local functions.
transformSubExps :: ASTMapper LiftM
transformSubExps =
  identityMapper
    { mapOnExp = transformExp,
      mapOnStructType = transformType,
      mapOnParamType = transformType,
      mapOnResRetType = transformRetType
    }

transformType :: TypeBase Exp o -> LiftM (TypeBase Exp o)
transformType = bitraverse transformExp pure

transformRetType :: ResRetType -> LiftM ResRetType
transformRetType (RetType dims t) = RetType dims <$> transformType t

transformPat :: (ASTMappable (PatBase Info VName t)) => PatBase Info VName t -> LiftM (PatBase Info VName t)
transformPat = astMap transformSubExps

transformAppRes :: Info AppRes -> LiftM (Info AppRes)
transformAppRes = traverse $ astMap transformSubExps

transformExp :: Exp -> LiftM Exp
transformExp (AppExp (LetFun (fname, _) (tparams, params, _, Info ret, funbody) body _) _) = do
  params' <- mapM transformPat params
  ret' <- transformRetType ret
  funbody' <- bindingParams (map typeParamName tparams) params' $ transformExp funbody
  fname' <- newVName $ "lifted_" <> baseName fname
  lifted_call <- liftFunction fname' tparams params' ret' funbody'
  replacing fname lifted_call $ transformExp body
transformExp e@(Lambda params body _ (Info ret) _) = do
  params' <- mapM transformPat params
  ret' <- transformRetType ret
  body' <- bindingParams [] params' $ transformExp body
  fname <- newVName "lifted_lambda"
  liftFunction fname [] params' ret' body' <*> transformType (typeOf e)
transformExp (AppExp (LetPat sizes pat e body loc) appres) = do
  e' <- transformExp e
  pat' <- transformPat pat
  body' <- bindingLetPat (map sizeName sizes) pat' $ transformExp body
  AppExp (LetPat sizes pat' e' body' loc) <$> transformAppRes appres
transformExp (AppExp (Match e cases loc) appres) = do
  e' <- transformExp e
  cases' <- mapM transformCase cases
  AppExp (Match e' cases' loc) <$> transformAppRes appres
  where
    transformCase (CasePat case_pat case_e case_loc) = do
      case_pat' <- transformPat case_pat
      CasePat case_pat'
        <$> bindingLetPat [] case_pat' (transformExp case_e)
        <*> pure case_loc
transformExp (AppExp (Loop sizes pat args form body loc) appres) = do
  args' <- transformExp $ loopInitExp args
  pat' <- transformPat pat
  bindingParams sizes [pat'] $ do
    form' <- astMap transformSubExps form
    body' <- bindingForm form' $ transformExp body
    AppExp (Loop sizes pat' (LoopInitExplicit args') form' body' loc)
      <$> transformAppRes appres
transformExp (Var v (Info t) loc) = do
  t' <- transformRefType t
  -- Note that function-typed variables can only occur in expressions,
  -- not in other places where VNames/QualNames can occur.
  asks $ maybe (Var v (Info t') loc) ($ t') . M.lookup (qualLeaf v) . envReplace
transformExp e = astMap transformSubExps e

-- | Transform the type of a reference, caching the result. Since we also
-- recursively transform the references in sizes of the type, which will
-- eventually hit this function via 'transformExp', we get away with only
-- transforming each type once per top level function.
transformRefType :: StructType -> LiftM StructType
transformRefType t = do
  prev <- gets $ M.lookup t . stateRefTypes
  case prev of
    Just t' -> pure t'
    Nothing -> do
      t' <- transformType t
      modify $ \s -> s {stateRefTypes = M.insert t t' $ stateRefTypes s}
      pure t'

transformValBind :: ValBind -> LiftM ()
transformValBind vb = do
  modify $ \s -> s {stateRefTypes = mempty}
  e <-
    bindingParams (map typeParamName $ valBindTypeParams vb) (valBindParams vb) $
      transformExp (valBindBody vb)
  addValBind $ vb {valBindBody = e}

{-# NOINLINE transformProg #-}

-- | Perform the transformation.
transformProg :: (MonadFreshNames m) => [ValBind] -> m [ValBind]
transformProg vbinds =
  modifyNameSource $ \namesrc ->
    runLiftM namesrc $ mapM_ transformValBind vbinds
