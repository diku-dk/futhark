{-# LANGUAGE Strict #-}

-- | Facilities for type-checking terms.  Factored out of
-- "Language.Futhark.TypeChecker.Terms" to prevent the module from
-- being gigantic.
--
-- Incidentally also a nice place to put Haddock comments to make the
-- internal API of the type checker easier to browse.
module Language.Futhark.TypeChecker.Terms.Monad
  ( TermTypeM,
    runTermTypeM,
    ValBinding (..),
    SizeSource (SourceSlice),
    Inferred (..),
    Checking (..),
    withEnv,
    localScope,
    TermEnv (..),
    TermScope (..),
    TermTypeState (..),
    onFailure,
    extSize,
    expType,
    expTypeFully,
    constrain,
    instTyVars,
    replaceTyVars,
    replaceTyVarsAbsorbable,
    updateTypes,
    Names,

    -- * Primitive checking
    unifies,
    checkExpForSize,
    checkTypeExpNonrigid,
    checkTypeExpQuantified,
    lookupVar,
    lookupMod,
    typeSchemes,
    lookupAbsTy,

    -- * Sizes
    isInt64,
    hasBinding,

    -- * Control flow
    incLevel,

    -- * Errors
    unusedSize,
  )
where

import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Bifunctor
import Data.Bitraversable
import Data.Foldable
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Set qualified as S
import Data.Text qualified as T
import Futhark.FreshNames hiding (newName)
import Futhark.FreshNames qualified
import Futhark.Util.Pretty hiding (space)
import Language.Futhark
import Language.Futhark.Traversals
import Language.Futhark.TypeChecker.Constraints (TyVar)
import Language.Futhark.TypeChecker.Error
import Language.Futhark.TypeChecker.Monad hiding (BoundV, lookupAbsTy, lookupMod, stateNameSource)
import Language.Futhark.TypeChecker.Monad qualified as TypeM
import Language.Futhark.TypeChecker.Terms.Scope hiding (envToTermScope, initialTermScope, lookupQualNameEnv)
import Language.Futhark.TypeChecker.Terms.Scope qualified as Scope
import Language.Futhark.TypeChecker.Types
import Language.Futhark.TypeChecker.Unify
import Prelude hiding (abs, mod)

type Names = S.Set VName

unusedSize :: (MonadTypeChecker m) => SizeBinder VName -> m a
unusedSize p =
  typeError p mempty . withIndexLink "unused-size" $
    "Size" <+> pretty p <+> "unused in pattern."

data Checking
  = CheckingApply (Maybe (QualName VName)) Exp StructType StructType
  | CheckingReturn ResRetType StructType
  | CheckingAscription StructType StructType
  | CheckingLetGeneralise Name
  | CheckingParams (Maybe Name)
  | CheckingPat (PatBase Info VName StructType) (Inferred StructType)
  | CheckingLoopBody StructType StructType
  | CheckingLoopInitial StructType StructType
  | CheckingRecordUpdate [Name] StructType StructType
  | CheckingBranches StructType StructType

instance Pretty Checking where
  pretty (CheckingApply f e expected actual) =
    header
      </> "Expected:"
      <+> align (pretty expected)
      </> "Actual:  "
      <+> align (pretty actual)
    where
      header =
        case f of
          Nothing ->
            "Cannot apply function to"
              <+> dquotes (shorten $ group $ pretty e)
              <> " (invalid type)."
          Just fname ->
            "Cannot apply"
              <+> dquotes (pretty fname)
              <+> "to"
              <+> dquotes (align $ shorten $ group $ pretty e)
              <> " (invalid type)."
  pretty (CheckingReturn expected actual) =
    "Function body does not have expected type."
      </> "Expected:"
      <+> align (pretty expected)
      </> "Actual:  "
      <+> align (pretty actual)
  pretty (CheckingAscription expected actual) =
    "Expression does not have expected type from explicit ascription."
      </> "Expected:"
      <+> align (pretty expected)
      </> "Actual:  "
      <+> align (pretty actual)
  pretty (CheckingLetGeneralise fname) =
    "Cannot generalise type of" <+> dquotes (pretty fname) <> "."
  pretty (CheckingParams fname) =
    "Invalid use of parameters in" <+> dquotes fname' <> "."
    where
      fname' = maybe "anonymous function" pretty fname
  pretty (CheckingPat pat NoneInferred) =
    "Invalid pattern" <+> dquotes (pretty pat) <> "."
  pretty (CheckingPat pat (Ascribed t)) =
    "Pattern"
      </> indent 2 (pretty pat)
      </> "cannot match value of type"
      </> indent 2 (pretty t)
  pretty (CheckingLoopBody expected actual) =
    "Loop body does not have expected type."
      </> "Expected:"
      <+> align (pretty expected)
      </> "Actual:  "
      <+> align (pretty actual)
  pretty (CheckingLoopInitial expected actual) =
    "Initial loop values do not have expected type."
      </> "Expected:"
      <+> align (pretty expected)
      </> "Actual:  "
      <+> align (pretty actual)
  pretty (CheckingRecordUpdate fs expected actual) =
    "Type mismatch when updating record field"
      <+> dquotes fs'
      <> "."
        </> "Existing:"
        <+> align (pretty expected)
        </> "New:     "
        <+> align (pretty actual)
    where
      fs' = mconcat $ punctuate "." $ map pretty fs
  pretty (CheckingBranches t1 t2) =
    "Branches differ in type."
      </> "Former:"
      <+> pretty t1
      </> "Latter:"
      <+> pretty t2

-- | Type checking happens with access to this environment.  The
-- 'TermScope' will be extended during type-checking as bindings come into
-- scope.
data TermEnv = TermEnv
  { termScope :: TermScope Size,
    termChecking :: Maybe Checking,
    termLevel :: Level,
    termCheckExp :: ExpBase Info VName -> TermTypeM Exp,
    termOuterEnv :: Env,
    termTySet :: TySet,
    termTyVars :: M.Map TyVar (TypeBase () NoMode),
    termImportName :: ImportName
  }

-- | The scope, with sized types. See
-- "Language.Futhark.TypeChecker.Terms.Scope".
envToTermScope :: Env -> TermScope Size
envToTermScope = Scope.envToTermScope id

withEnv :: TermEnv -> Env -> TermEnv
withEnv tenv env = tenv {termScope = termScope tenv <> envToTermScope env}

-- | Wrap a function name to give it a vacuous Eq instance for SizeSource.
newtype FName = FName (Maybe (QualName VName))
  deriving (Show)

instance Eq FName where
  _ == _ = True

instance Ord FName where
  compare _ _ = EQ

-- | What was the source of some existential size?  This is used for
-- using the same existential variable if the same source is
-- encountered in multiple locations.
data SizeSource
  = SourceArg FName (ExpBase NoInfo VName)
  | SourceSlice
      (Maybe Size)
      (Maybe (ExpBase NoInfo VName))
      (Maybe (ExpBase NoInfo VName))
      (Maybe (ExpBase NoInfo VName))
  deriving (Eq, Ord, Show)

-- | The state is a set of constraints and a counter for generating
-- type names.  This is distinct from the usual counter we use for
-- generating unique names, as these will be user-visible.
data TermTypeState = TermTypeState
  { stateConstraints :: Constraints,
    stateCounter :: !Int,
    stateWarnings :: Warnings,
    stateNameSource :: VNameSource
  }

newtype TermTypeM a
  = TermTypeM
      ( ReaderT
          TermEnv
          (StateT TermTypeState (Except (Warnings, TypeError)))
          a
      )
  deriving
    ( Monad,
      Functor,
      Applicative,
      MonadReader TermEnv,
      MonadState TermTypeState
    )

instance MonadError TypeError TermTypeM where
  throwError e = TermTypeM $ do
    ws <- gets stateWarnings
    throwError (ws, e)

  catchError (TermTypeM m) f =
    TermTypeM $ m `catchError` f'
    where
      f' (_, e) = let TermTypeM m' = f e in m'

incCounter :: TermTypeM Int
incCounter = do
  s <- get
  put s {stateCounter = stateCounter s + 1}
  pure $ stateCounter s

constrain :: VName -> Constraint -> TermTypeM ()
constrain v c = do
  lvl <- curLevel
  modifyConstraints $ M.insert v (lvl, c)

instance MonadUnify TermTypeM where
  getConstraints = gets stateConstraints
  putConstraints x = modify $ \s -> s {stateConstraints = x}

  curLevel = asks termLevel

  newDimVar usage rigidity name = do
    dim <- newTypeName name
    case rigidity of
      Rigid rsrc -> constrain dim $ UnknownSize (locOf usage) rsrc
      Nonrigid -> constrain dim $ Size Nothing usage
    pure dim

  unifyError loc notes bcs doc = do
    checking <- asks termChecking
    case checking of
      Just checking' ->
        throwError $
          TypeError (locOf loc) notes $
            pretty checking' <> line </> doc <> pretty bcs
      Nothing ->
        throwError $ TypeError (locOf loc) notes $ doc <> pretty bcs

  matchError loc notes bcs t1 t2 = do
    checking <- asks termChecking
    case checking of
      Just checking'
        | hasNoBreadCrumbs bcs ->
            throwError $
              TypeError (locOf loc) notes $
                pretty checking'
        | otherwise ->
            throwError $
              TypeError (locOf loc) notes $
                pretty checking' <> line </> doc <> pretty bcs
      Nothing ->
        throwError $ TypeError (locOf loc) notes $ doc <> pretty bcs
    where
      doc =
        "Types"
          </> indent 2 (pretty t1)
          </> "and"
          </> indent 2 (pretty t2)
          </> "do not match."

-- | Register the named parameters of arrows within a type as size parameters
-- ('BinderSize'), so that unification can reconstruct dependent function types
-- by linking instantiated sizes to them (the connection between a binder and
-- its uses is erased by the unsized pass). See Note [Size Inference] in
-- Language.Futhark.TypeChecker.Terms.
registerBinders :: Loc -> TypeBase Size o -> TermTypeM ()
registerBinders loc (Scalar (Arrow _ pn _ ta (RetType _ tr))) = do
  case pn of
    Named pv -> constrain pv $ BinderSize loc
    Unnamed -> pure ()
  registerBinders loc ta
  registerBinders loc tr
registerBinders loc (Scalar (Record fs)) =
  mapM_ (registerBinders loc) fs
registerBinders loc (Scalar (Sum cs)) =
  mapM_ (mapM_ (registerBinders loc)) cs
registerBinders loc (Scalar (TypeVar _ _ targs)) =
  mapM_ onTArg targs
  where
    onTArg (TypeArgType ta) = registerBinders loc ta
    onTArg TypeArgDim {} = pure ()
registerBinders _ (Scalar Prim {}) = pure ()
registerBinders loc (Array _ _ et) = registerBinders loc (Scalar et)

-- | Replace type variables inferred by the unsized type checker
-- with their solutions, instantiating their sizes with fresh
-- (non-absorbable) size variables. See Note [Size Inference] in
-- Language.Futhark.TypeChecker.Terms.
replaceTyVars :: SrcLoc -> TypeBase Size o -> TermTypeM (TypeBase Size o)
replaceTyVars = replaceTyVarsWith False

-- | Like 'replaceTyVars', but the fresh sizes may be determined to
-- be existential by unification, like instantiated sizes. This is
-- used for holes, which adopt whatever type the context provides.
-- See Note [Size Inference] in Language.Futhark.TypeChecker.Terms.
replaceTyVarsAbsorbable :: SrcLoc -> TypeBase Size o -> TermTypeM (TypeBase Size o)
replaceTyVarsAbsorbable = replaceTyVarsWith True

replaceTyVarsWith :: Bool -> SrcLoc -> TypeBase Size o -> TermTypeM (TypeBase Size o)
replaceTyVarsWith absorbable loc orig_t = do
  tyvars <- asks termTyVars
  let f ::
        TypeBase Size o ->
        StateT (M.Map VName (TypeBase Size NoMode)) TermTypeM (TypeBase Size o)
      f (Scalar (Prim t)) = pure $ Scalar $ Prim t
      f
        (Scalar (TypeVar o (QualName [] v) []))
          | Just t <- M.lookup v tyvars = do
              -- Multiple occurrences of the same type variable must
              -- be given the same sizes.
              seen <- get
              case M.lookup v seen of
                Just t' -> pure $ second (const o) t'
                Nothing -> do
                  let usage = mkUsage loc "replaceTyVars"
                  (t', drepl) <-
                    lift $ allDimsFreshInType usage Nonrigid "dv" (second (const o) t)
                  -- The sizes are instantiated sizes: 'Unlifted' unless
                  -- absorbable, so they can be linked to binders of the
                  -- type itself (reconstructing dependent function
                  -- types) but only absorb existentials when absorbable.
                  -- See Note [Size Inference].
                  lift . forM_ (M.keys drepl) $ \d ->
                    constrain d $ InstSize (InstTypeParam (if absorbable then Lifted else Unlifted)) usage
                  lift $ registerBinders (locOf loc) t'
                  modify $ M.insert v $ second (const NoMode) t'
                  pure t'
          | otherwise =
              pure $ Scalar (TypeVar o (QualName [] v) [])
      f (Scalar (TypeVar o qn targs)) =
        Scalar . TypeVar o qn <$> mapM onTyArg targs
        where
          onTyArg (TypeArgDim e) = pure $ TypeArgDim e
          onTyArg (TypeArgType t) = TypeArgType <$> f t
      f (Scalar (Record fs)) =
        Scalar . Record <$> traverse f fs
      f (Scalar (Sum fs)) =
        Scalar . Sum <$> traverse (mapM f) fs
      f (Scalar (Arrow o pname d ta (RetType ext tr))) = do
        ta' <- f ta
        tr' <- f tr
        pure $ Scalar $ Arrow o pname d ta' $ RetType ext tr'
      f (Array o shape t) =
        arrayOfWithAliases o shape <$> f (Scalar t)

  evalStateT (f orig_t) mempty

-- | Instantiate the type parameters of a type scheme with the types
-- inferred by the unsized type checker, creating fresh variables for
-- their sizes. See Note [Size Inference] in
-- Language.Futhark.TypeChecker.Terms.
instTyVars ::
  (Substitutable (TypeBase Size o)) =>
  SrcLoc ->
  -- | The type parameters being instantiated, along with their
  -- liftedness.
  M.Map VName Liftedness ->
  TypeBase () o ->
  TypeBase Size o ->
  TermTypeM (TypeBase Size o)
instTyVars loc names orig_t1 orig_t2 = do
  tyvars <- asks termTyVars
  let f ::
        TypeBase d o ->
        TypeBase Size o ->
        StateT (M.Map VName (TypeBase Size NoMode)) TermTypeM (TypeBase Size o)
      f
        (Scalar (TypeVar o (QualName [] v1) []))
        t2
          | Just t <- M.lookup v1 tyvars =
              f (second (const o) t) t2
      f (Scalar (Record fs1)) (Scalar (Record fs2)) =
        Scalar . Record <$> sequence (M.intersectionWith f fs1 fs2)
      f (Scalar (Sum fs1)) (Scalar (Sum fs2)) =
        Scalar . Sum <$> sequence (M.intersectionWith (zipWithM f) fs1 fs2)
      -- Note: annotations are always taken from the second type, as
      -- the first (inferred) type comes from the unsized type
      -- checker, which does not track them.
      f
        (Scalar (Arrow _ _ _ t1a (RetType _ t1r)))
        (Scalar (Arrow o pname d t2a (RetType ext t2r))) = do
          ta <- f t1a t2a
          tr <- f t1r t2r
          pure $ Scalar $ Arrow o pname d ta $ RetType ext tr
      f
        (Array _ (Shape (_ : ds1)) t1)
        (Array o (Shape (d : ds2)) t2) =
          arrayOfWithAliases o (Shape [d])
            <$> f (arrayOf (Shape ds1) (Scalar t1)) (arrayOf (Shape ds2) (Scalar t2))
      f
        (Scalar (TypeVar _ v1 targs1))
        (Scalar (TypeVar o v2 targs2))
          -- If v2 is a type parameter being instantiated, it must be
          -- handled by the general case below.
          | qualLeaf v2 `M.notMember` names,
            length targs1 == length targs2 =
              Scalar . TypeVar o v1 <$> zipWithM g targs1 targs2
          where
            g (TypeArgType t1) (TypeArgType t2) =
              TypeArgType <$> f t1 t2
            g _ targ = pure targ
      f t1 t2 = do
        let usage = mkUsage loc "instantiation"
            mkNew = fst <$> lift (allDimsFreshInType usage Nonrigid "dv" t1)
        case t2 of
          Scalar (TypeVar o (QualName [] v2) [])
            | Just l <- M.lookup v2 names -> do
                seen <- get
                case M.lookup v2 seen of
                  Nothing -> do
                    (t, drepl) <- lift $ allDimsFreshInType usage Nonrigid "dv" t1
                    -- These are canonical instantiated sizes, which
                    -- unification may determine to be existential.
                    lift $ forM_ (M.keys drepl) $ \d ->
                      constrain d $ InstSize (InstTypeParam l) usage
                    -- Named parameters of arrows inside the instantiated type
                    -- are registered as size parameters, such that unification
                    -- can reconstruct dependent function types by linking
                    -- instantiated sizes to them.
                    unless (null drepl) $ lift $ registerBinders (locOf loc) t
                    modify $ M.insert v2 $ second (const NoMode) t
                    pure t
                  Just t -> do
                    -- Another occurrence of an already instantiated
                    -- type parameter. The sizes must be given
                    -- distinct names, as each occurrence denotes a
                    -- distinct existential size if the instantiated
                    -- size turns out to be existential.
                    occ <- lift incCounter
                    let onDim (Var (QualName _ c) info dloc) = do
                          d <- lift $ newDimVar usage Nonrigid "dv"
                          lift $ constrain d $ CopySize c occ usage
                          pure $ Var (qualName d) info dloc
                        onDim d = pure d
                    second (const o) <$> bitraverse onDim pure t
          _ -> mkNew

  (t, seen) <- runStateT (f orig_t1 orig_t2) mempty
  -- The walk above replaces occurrences of the type parameters at the type
  -- level, but the types of expressions that occur as *sizes* in the original
  -- type may also refer to the type parameters (e.g. a size 'length s - k'
  -- where 's' has a parametric type). An ordinary substitution fixes those, as
  -- substitution on expressions descends into their types.
  let substs = M.map (Subst [] . RetType []) seen
  pure $ applySubst (`M.lookup` substs) t

-- | Instantiate a type scheme with fresh variables for its size and
-- type parameters. Returns the names of the fresh size and type
-- variables and the instantiated type.
instTypeScheme ::
  QualName VName ->
  SrcLoc ->
  [TypeParam] ->
  StructType ->
  TypeBase () NoMode ->
  TermTypeM ([VName], StructType)
instTypeScheme qn loc tparams scheme_t inferred = do
  (names, substs) <- fmap (unzip . catMaybes) . forM tparams $ \tparam -> do
    case tparam of
      TypeParamType {} -> pure Nothing
      TypeParamDim v _ -> do
        i <- incCounter
        v' <- newID $ mkTypeVarName (baseName v) i
        -- The instantiation of a size parameter that is not witnessed by the
        -- parameters cannot be an existential size. See Note [Size Inference]
        -- in Language.Futhark.TypeChecker.Terms.
        let src
              | v `S.member` constructive = InstImplicitSizeParam
              | otherwise = InstSizeParam v qn
        constrain v' . InstSize src . mkUsage loc . docText $
          "instantiated size parameter of " <> dquotes (pretty qn)
        pure $ Just (v', (v, ExpSubst $ sizeFromName (qualName v') loc))

  let tp_names = M.fromList $ mapMaybe tpName tparams
      tpName (TypeParamType l v _) = Just (v, l)
      tpName TypeParamDim {} = Nothing
  t' <- instTyVars loc tp_names inferred $ applySubst (`lookup` substs) scheme_t
  pure (names, t')
  where
    constructive =
      foldMap (fst . determineSizeWitnesses . toStruct . snd) . fst $
        unfoldFunType scheme_t

lookupQualNameEnv :: QualName VName -> TermTypeM (TermScope Size)
lookupQualNameEnv qn = asks $ \tenv -> Scope.lookupQualNameEnv id (termScope tenv) qn

lookupMod :: QualName VName -> TermTypeM Mod
lookupMod qn@(QualName _ name) = do
  scope <- lookupQualNameEnv qn
  case M.lookup name $ scopeModTable scope of
    Nothing -> error $ "lookupMod: " <> show qn
    Just m -> pure m

localScope :: (TermScope Size -> TermScope Size) -> TermTypeM a -> TermTypeM a
localScope f = local $ \tenv -> tenv {termScope = f $ termScope tenv}

instance MonadTypeChecker TermTypeM where
  warnings ws =
    modify $ \s -> s {stateWarnings = stateWarnings s <> ws}

  warn loc problem = warnings $ singleWarning (locOf loc) problem

  newName v = do
    s <- get
    let (v', src') = Futhark.FreshNames.newName (stateNameSource s) v
    put $ s {stateNameSource = src'}
    pure v'

  newTypeName name = do
    i <- incCounter
    newID $ mkTypeVarName name i

  bindVal v (TypeM.BoundV tps t) = localScope $ \scope ->
    scope {scopeVtable = M.insert v (BoundV tps t) $ scopeVtable scope}

  lookupType qn = do
    outer_env <- asks termOuterEnv
    scope <- lookupQualNameEnv qn
    case M.lookup (qualLeaf qn) $ scopeTypeTable scope of
      Nothing -> error $ "lookupType: " <> show qn
      Just (TypeAbbr l ps (RetType dims def)) ->
        pure
          ( ps,
            RetType dims $ qualifyTypeVars outer_env (map typeParamName ps) (qualQuals qn) def,
            l
          )

  typeError loc notes s = do
    checking <- asks termChecking
    case checking of
      Just checking' ->
        throwError $ TypeError (locOf loc) notes (pretty checking' <> line </> s)
      Nothing ->
        throwError $ TypeError (locOf loc) notes s

lookupVar :: SrcLoc -> QualName VName -> StructType -> TermTypeM StructType
lookupVar loc qn@(QualName qs name) inst_t = do
  scope <- lookupQualNameEnv qn
  outer_env <- asks termOuterEnv
  -- Top-level value bindings are not in the term scope (see
  -- 'envToTermScopeNoVals'); look them up on demand in the outer
  -- environment.
  case M.lookup name (scopeVtable scope)
    `mplus` Scope.lookupOuterVal id outer_env name of
    Nothing ->
      error $ "lookupVar: " <> show qn
    Just (BoundV tparams bound_t) ->
      if null tparams && null qs
        then pure bound_t
        else do
          (tnames, t) <- instTypeScheme qn loc tparams bound_t $ first (const ()) inst_t
          pure $ qualifyTypeVars outer_env tnames qs t
    Just EqualityF ->
      replaceTyVars loc inst_t
    Just OverloadedF {} ->
      replaceTyVars loc inst_t
    -- See Note [Checking recursive functions] in
    -- Language.Futhark.TypeChecker.Terms.
    Just RecursiveV -> do
      (ext, t) <- existentialResult <$> replaceTyVars loc inst_t
      -- The sizes are now bound by the type, so they are not size variables
      -- to be solved.
      modifyConstraints (`M.withoutKeys` S.fromList ext)
      pure t

-- | Make the sizes of the final result of a function type existential, unless
-- a parameter mentions them, and return them. Each application of the function
-- may then return a different size, as each call of a recursive function may.
existentialResult :: TypeBase Size o -> ([VName], TypeBase Size o)
existentialResult = go mempty
  where
    go :: S.Set VName -> TypeBase Size u -> ([VName], TypeBase Size u)
    go bound (Scalar (Arrow o pn d ta (RetType ext tr))) =
      let bound' = bound <> fvVars (freeInType ta)
       in case tr of
            Scalar Arrow {} ->
              Scalar . Arrow o pn d ta . RetType ext <$> go bound' tr
            _ ->
              let new = filter (`S.notMember` bound') $ S.toList $ fvVars $ freeInType tr
               in (new, Scalar $ Arrow o pn d ta $ RetType (ext <> new) tr)
    go _ t = ([], t)

-- | A pure function for looking up the type scheme of a global name. Used by
-- consumption checking to exploit parametricity; see Note [Parametric results]
-- in "Language.Futhark.TypeChecker.Consumption".
typeSchemes :: TermTypeM (QualName VName -> Maybe TypeM.BoundV)
typeSchemes = do
  scope <- asks termScope
  outer_env <- asks termOuterEnv
  pure $ \qn@(QualName _ name) ->
    case (M.lookup name . scopeVtable =<< Scope.lookupQualNameEnvMaybe id scope qn)
      `mplus` Scope.lookupOuterVal id outer_env name of
      Just (BoundV tparams t) -> Just (TypeM.BoundV tparams t)
      _ -> Nothing

-- | Look up the liftedness of an abstract type.
lookupAbsTy :: QualName VName -> TermTypeM Liftedness
lookupAbsTy v | isIntrinsic (qualLeaf v) = pure Unlifted
lookupAbsTy v = do
  abs <- asks termTySet
  case M.lookup v abs of
    Just l -> pure l
    Nothing ->
      error $
        unlines
          [ "lookupAbsTy: " <> prettyString v,
            "known: " <> show abs
          ]

onFailure :: Checking -> TermTypeM a -> TermTypeM a
onFailure c = local $ \env -> env {termChecking = Just c}

extSize :: SrcLoc -> SizeSource -> TermTypeM (Size, Maybe VName)
extSize loc e = do
  let rsrc = case e of
        SourceArg (FName fname) e' ->
          RigidArg fname $ prettyTextOneLine e'
        SourceSlice d i j s ->
          RigidSlice d $ prettyTextOneLine $ DimSlice i j s
  d <- newRigidDim loc rsrc "n"
  pure
    ( sizeFromName (qualName d) loc,
      Just d
    )

incLevel :: TermTypeM a -> TermTypeM a
incLevel = local $ \env -> env {termLevel = termLevel env + 1}

-- | Get the type of an expression. Currently no different from
-- 'typeOf', but kept as the counterpart of 'expTypeFully'.
expType :: Exp -> TermTypeM StructType
expType = pure . typeOf

-- | Get the type of an expression, with all type variables
-- substituted.  Slower than 'expType', but sometimes necessary.
-- Never call 'typeOf' directly (except in a few carefully inspected
-- locations)!
expTypeFully :: Exp -> TermTypeM StructType
expTypeFully = normTypeFully . typeOf

-- | Replace all type variables with their concrete types.
updateTypes :: (ASTMappable e) => e -> TermTypeM e
updateTypes = astMap tv
  where
    tv =
      ASTMapper
        { mapOnExp = astMap tv,
          mapOnName = pure,
          mapOnStructType = normTypeFully,
          mapOnParamType = normTypeFully,
          mapOnResRetType = normTypeFully
        }

--- Basic checking

unifies :: T.Text -> StructType -> Exp -> TermTypeM Exp
unifies why t e = do
  unify (mkUsage (srclocOf e) why) t . toStruct =<< expType e
  pure e

-- | Check a size expression in a type expression.
checkExpForSize :: ExpBase Info VName -> TermTypeM Exp
checkExpForSize e = do
  checker <- asks termCheckExp
  e' <- checker e
  when (hasBinding e') $
    typeError (srclocOf e') mempty . withIndexLink "size-expression-bind" $
      "Size expression with binding is forbidden."
  let t = toStruct $ typeOf e'
  unify (mkUsage (locOf e') "Size expression") t (Scalar (Prim (Signed Int64)))
  updateTypes e'

-- | Check a type expression whose anonymous sizes and existentially
-- quantified sizes are all flexible size variables, which are returned.
checkTypeExpNonrigid :: TypeExp Exp VName -> TermTypeM (TypeExp Exp VName, ResType, [VName])
checkTypeExpNonrigid te = do
  (te', RetType dims st, svars) <- checkTypeExpQuantified te
  forM_ dims $ \v ->
    constrain v $ Size Nothing $ mkUsage (srclocOf te) "anonymous size in type expression"
  pure (te', st, svars ++ dims)

-- | Check a type expression whose anonymous sizes are flexible size variables,
-- which are returned. The sizes it explicitly quantifies existentially are
-- given unique names, but left unconstrained.
checkTypeExpQuantified :: TypeExp Exp VName -> TermTypeM (TypeExp Exp VName, ResRetType, [VName])
checkTypeExpQuantified te = do
  (te', svars, anon, rettype, _l) <- checkTypeExp checkExpForSize te

  -- No guarantee that the locally bound sizes in rettype are globally unique,
  -- but we want to turn them into size variables, so let's give them some
  -- unique names.
  rettype' <- renameRetType rettype

  forM_ (svars ++ anon) $ \v ->
    constrain v $ Size Nothing $ mkUsage (srclocOf te) "anonymous size in type expression"
  pure (te', rettype', svars ++ anon)

--- Sizes

-- | Does the expression bind names? Such an expression cannot be put in a
-- type.
hasBinding :: Exp -> Bool
hasBinding Lambda {} = True
hasBinding (AppExp LetPat {} _) = True
hasBinding (AppExp LetFun {} _) = True
hasBinding (AppExp Loop {} _) = True
hasBinding (AppExp LetWith {} _) = True
hasBinding (AppExp Match {} _) = True
hasBinding e = isNothing $ astMap m e
  where
    m =
      identityMapper {mapOnExp = \e' -> if hasBinding e' then Nothing else Just e'}

isInt64 :: Exp -> Maybe Int64
isInt64 (Literal (SignedValue (Int64Value k')) _) = Just $ fromIntegral k'
isInt64 (IntLit k' _ _) = Just $ fromInteger k'
isInt64 (Negate x _) = negate <$> isInt64 x
isInt64 (Parens x _) = isInt64 x
isInt64 _ = Nothing

-- Running

initialTermScope :: TermScope Size
initialTermScope = Scope.initialTermScope id

runTermTypeM :: (ExpBase Info VName -> TermTypeM Exp) -> M.Map TyVar (TypeBase () NoMode) -> TermTypeM a -> TypeM a
runTermTypeM checker tyvars (TermTypeM m) = do
  initial_scope <- (initialTermScope <>) . Scope.envToTermScopeNoVals <$> askEnv
  name <- askImportName
  outer_env <- askEnv
  src <- gets TypeM.stateNameSource
  abs <- getTySet
  let initial_tenv =
        TermEnv
          { termScope = initial_scope,
            termChecking = Nothing,
            termLevel = 0,
            termCheckExp = checker,
            termImportName = name,
            termOuterEnv = outer_env,
            termTySet = abs,
            termTyVars = tyvars
          }
      initial_state =
        TermTypeState
          { stateConstraints = mempty,
            stateCounter = 0,
            stateWarnings = mempty,
            stateNameSource = src
          }
  case runExcept (runStateT (runReaderT m initial_tenv) initial_state) of
    Left (ws, e) -> do
      warnings ws
      throwError e
    Right (a, TermTypeState {stateNameSource, stateWarnings}) -> do
      warnings stateWarnings
      modify $ \s -> s {TypeM.stateNameSource = stateNameSource}
      pure a
