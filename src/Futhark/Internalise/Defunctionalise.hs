-- | Defunctionalization of typed, monomorphic Futhark programs without modules.
module Futhark.Internalise.Defunctionalise (transformProg) where

import Control.Monad
import Control.Monad.Identity
import Control.Monad.Reader
import Control.Monad.State
import Data.Bifunctor
import Data.Bitraversable
import Data.List (partition)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Set qualified as S
import Futhark.Error (compilerLimitationS)
import Futhark.IR.Pretty ()
import Futhark.MonadFreshNames
import Futhark.Util (nubOrd)
import Language.Futhark
import Language.Futhark.Traversals
import Language.Futhark.TypeChecker.Types (Subst (..), applySubst)

-- | Where a function comes from.
data FunOrigin
  = -- | A top-level binding.
    OriginBinding VName
  | -- | The eta-expansion of a variable bound to a function.
    OriginEta VName
  | -- | A lambda, identified by a fresh name.
    OriginFresh VName
  deriving (Eq, Ord, Show)

-- | Identifies the parameters and body of a function: where it comes from, and
-- how many of its parameters have been applied.
data FunId = FunId FunOrigin Int
  deriving (Eq, Ord, Show)

-- | A static value stores additional information about the result of
-- defunctionalization of an expression, aside from the residual expression.
data StaticVal
  = -- | A first-order value.  Its mode (freshness) is meaningful only where the
    -- value is used as a parameter, and is converted at those boundaries; see
    -- 'paramTypeFromSV'.
    Dynamic ResType
  | -- | A function, and the sizes of the current scope that its free sizes
    -- stand for.
    LambdaSV Fun [SizeSubst]
  | RecordSV (M.Map Name StaticVal)
  | -- | The constructor that is actually present, plus
    -- the others that are not.
    SumSV Name [StaticVal] (M.Map Name [ResType])
  | -- | A top-level function whose next parameter is order-zero, and the
    -- static value of applying it.
    TopFun StaticVal
  | IntrinsicSV
  deriving (Show)

-- | A function value, parameterised over its free sizes. See Note
-- [Specialisation keys].
data Fun = Fun
  { funId :: FunId,
    -- | Free sizes of the parameters, body, return type, and closure. These can
    -- be seen as size parameters.
    funSizes :: [VName],
    -- | The remaining parameters, the first of which is the one applied next.
    funParams :: NE.NonEmpty (Pat ParamType),
    funRet :: ResRetType,
    funBody :: Exp,
    -- | The lexical closure.
    funEnv :: Env
  }
  deriving (Show)

-- | The instantiation of the size parameters of a function.
funInst :: Fun -> [SizeSubst] -> M.Map VName SizeSubst
funInst fun = M.fromList . zip (funSizes fun)

-- | A top-level binding: its type scheme, and its static value, which is
-- polymorphic in the size parameters of the type scheme. The static value may
-- not be known yet; see Note [Lifting and recursion].
data Global = Global [VName] StructType (Maybe StaticVal)
  deriving (Show)

-- | Environment mapping local variable names to their static values.
type Env = M.Map VName StaticVal

-- | The static value of a first-order value of the given type.
dynamic :: StructType -> StaticVal
dynamic = Dynamic . toRes Nonfresh

-- | A first-order expression and its static value.
firstOrder :: Exp -> (Exp, StaticVal)
firstOrder e = (e, dynamic $ typeOf e)

-- | Bind the name of a top-level binding to its static value, if known.
topBinding :: ValBind -> Maybe StaticVal -> M.Map VName Global
topBinding valbind sv =
  M.insert
    (valBindName valbind)
    (uncurry Global (first (map typeParamName) $ valBindTypeScheme valbind) sv)
    ext_sizes
  where
    i64 = Scalar $ Prim $ Signed Int64
    Info (RetType ret_dims _) = valBindRetType valbind
    ext_sizes
      | null (valBindParams valbind) =
          M.fromList [(d, Global [] i64 $ Just $ dynamic i64) | d <- ret_dims]
      | otherwise = mempty

localEnv :: (Env -> Env) -> DefM a -> DefM a
localEnv f = local $ second f

-- | What a size may be replaced by: a size variable or a constant.
data SizeSubst
  = SubstNamed VName
  | SubstConst Int64
  deriving (Eq, Ord, Show)

-- | A size map as a function on sizes, which is the identity outside the
-- domain of the map.
substFun :: M.Map VName SizeSubst -> SizeSubst -> SizeSubst
substFun m (SubstNamed v) = M.findWithDefault (SubstNamed v) v m
substFun _ s = s

-- | Rename sizes, as a function on sizes.
renaming :: [(VName, VName)] -> SizeSubst -> SizeSubst
renaming = substFun . M.fromList . map (second SubstNamed)

renameSVSizes :: [(VName, VName)] -> StaticVal -> StaticVal
renameSVSizes = mapSVSizes . renaming

-- | The size of a dimension that may be substituted: a variable not bound
-- within the type itself, or a constant.
dimSubst :: S.Set VName -> Size -> Maybe SizeSubst
dimSubst bound (Var v _ _)
  | qualLeaf v `S.notMember` bound = Just $ SubstNamed $ qualLeaf v
dimSubst _ (IntLit k _ _) = Just $ SubstConst $ fromInteger k
dimSubst _ _ = Nothing

substDim :: SizeSubst -> SrcLoc -> Size
substDim (SubstNamed v) loc = sizeFromName (qualName v) loc
substDim (SubstConst k) loc = sizeFromInteger (toInteger k) loc

traverseTypeSizes ::
  (Applicative m) =>
  (SizeSubst -> m SizeSubst) ->
  TypeBase Size o ->
  m (TypeBase Size o)
traverseTypeSizes f = traverseDims onDim
  where
    onDim bound _ d =
      case dimSubst bound d of
        Just s -> (`substDim` srclocOf d) <$> f s
        Nothing -> pure d

mapTypeSizes :: (SizeSubst -> SizeSubst) -> TypeBase Size o -> TypeBase Size o
mapTypeSizes f = runIdentity . traverseTypeSizes (pure . f)

mapRetTypeSizes :: (SizeSubst -> SizeSubst) -> RetTypeBase Size o -> RetTypeBase Size o
mapRetTypeSizes f (RetType dims t) = RetType dims $ mapTypeSizes f' t
  where
    f' (SubstNamed v) | v `elem` dims = SubstNamed v
    f' s = f s

-- | Traverse the sizes of the current scope that a static value mentions. Of a
-- function, these are only the sizes its free sizes stand for.
traverseSVSizes :: (Applicative m) => (SizeSubst -> m SizeSubst) -> StaticVal -> m StaticVal
traverseSVSizes f sv =
  case sv of
    Dynamic t ->
      Dynamic <$> traverseTypeSizes f t
    LambdaSV fun args ->
      LambdaSV fun <$> traverse f args
    RecordSV fs ->
      RecordSV <$> traverse (traverseSVSizes f) fs
    SumSV c svs ts ->
      SumSV c
        <$> traverse (traverseSVSizes f) svs
        <*> traverse (traverse (traverseTypeSizes f)) ts
    TopFun sv' ->
      TopFun <$> traverseSVSizes f sv'
    IntrinsicSV ->
      pure IntrinsicSV

-- | Translate a static value to another scope.
mapSVSizes :: (SizeSubst -> SizeSubst) -> StaticVal -> StaticVal
mapSVSizes f = runIdentity . traverseSVSizes (pure . f)

-- | The size variables of the current scope that a static value mentions, in
-- order of occurrence and with duplicates.
svSizes :: StaticVal -> [VName]
svSizes = reverse . flip execState mempty . traverseSVSizes onSize
  where
    onSize s@(SubstNamed v) = s <$ modify (v :)
    onSize s = pure s

-- | Substitute sizes in an expression, both in its types and where it uses
-- them as values. The substituted sizes must be free in the expression, and
-- their replacements must not be bound in it.
substExp :: M.Map VName SizeSubst -> Exp -> Exp
substExp substs = onExp
  where
    f = substFun substs
    mapper =
      ASTMapper
        { mapOnExp = pure . onExp,
          mapOnName = pure,
          mapOnStructType = pure . mapTypeSizes f,
          mapOnParamType = pure . mapTypeSizes f,
          mapOnResRetType = pure . mapRetTypeSizes f
        }
    onExp (Var v t loc) =
      case M.lookup (qualLeaf v) substs of
        Just (SubstNamed v') -> Var (qualName v') t loc
        Just (SubstConst d) -> Literal (SignedValue (Int64Value d)) loc
        Nothing -> Var v (mapTypeSizes f <$> t) loc
    onExp e = runIdentity $ astMap mapper e

-- | A size in a specialisation key: a free size of the key or of the enclosing
-- function, by position, a constant, a name bound within the function or type,
-- or an 'anySize'.
data KeySize
  = KeyFree Int
  | KeyConst Int64
  | KeyBound VName
  | KeyAny Int
  deriving (Eq, Ord, Show)

-- | A 'StaticVal' as part of a specialisation key. See Note [Specialisation
-- keys].
data KeySV
  = KeyDynamic (TypeBase KeySize Freshness)
  | KeyLambda KeyFun [KeySize]
  | KeyRecord (M.Map Name KeySV)
  | KeySum Name [KeySV] (M.Map Name [TypeBase KeySize Freshness])
  deriving (Eq, Ord, Show)

-- | A t'Fun' as part of a specialisation key: its identity, and the types and
-- closure that are not determined by the identity.
data KeyFun
  = KeyFun FunId [TypeBase KeySize Diet] (TypeBase KeySize Freshness) (M.Map VName KeySV)
  deriving (Eq, Ord, Show)

type SpecKey = (KeySV, KeySV)

-- | The key of a size, given the free sizes in scope.
keySize :: [VName] -> SizeSubst -> KeySize
keySize free = onSize
  where
    positions = M.fromList $ zip free [0 ..]
    onSize (SubstNamed v) = maybe (KeyBound v) KeyFree $ M.lookup v positions
    onSize (SubstConst k) = KeyConst k

-- | The key of a type in which the given names are bound.
keyType :: (SizeSubst -> KeySize) -> S.Set VName -> TypeBase Size u -> TypeBase KeySize u
keyType f bound_outside = runIdentity . traverseDims onDim
  where
    onDim bound _ d =
      pure $ case (dimSubst (bound <> bound_outside) d, d) of
        (Just s, _) -> f s
        (Nothing, Var v _ _) -> KeyBound $ qualLeaf v
        (Nothing, _)
          | Just i <- isAnySize d -> KeyAny i
          | otherwise -> error $ "keyType: unexpected size " <> prettyString d

keySV :: (SizeSubst -> KeySize) -> StaticVal -> KeySV
keySV f (Dynamic t) = KeyDynamic $ keyType f mempty t
keySV f (LambdaSV fun args) = KeyLambda (keyFun fun) $ map f args
keySV f (RecordSV fs) = KeyRecord $ M.map (keySV f) fs
keySV f (SumSV c svs ts) =
  KeySum c (map (keySV f) svs) $ M.map (map (keyType f mempty)) ts
-- Top-level functions and intrinsics are eta-expanded when used as values.
keySV _ sv = error $ "keySV: unexpected " <> show sv

-- | The parameter and return types of a function are determined by its
-- identity, except for an eta-expansion, whose types are those of the variable
-- at the point of expansion, so they are part of the key.
keyFun :: Fun -> KeyFun
keyFun (Fun fid sizes ps (RetType ret_dims ret) _ env) =
  KeyFun
    fid
    (map (keyType f bound . patternType) (NE.toList ps))
    (keyType f (bound <> S.fromList ret_dims) ret)
    (M.map (keySV f) env)
  where
    f = keySize sizes
    bound = S.fromList $ foldMap patNames ps

-- | The key for applying a function to an argument, and its free sizes.
specKey :: StaticVal -> StaticVal -> (SpecKey, [VName])
specKey fsv arg_sv = ((keySV f fsv, keySV f arg_sv), free)
  where
    free = nubOrd $ svSizes fsv <> svSizes arg_sv
    f = keySize free

-- | A top-level function lifted for a specialisation: its name, the fresh names
-- it uses for the free sizes of the key, its return type, and the 'StaticVal'
-- of the result.
type Lifted = (VName, [VName], ResRetType, StaticVal)

-- | Maps a function specialisation - see 'SpecKey' - to the function lifted for
-- it. See Note [Lifting and recursion] and Note [Specialisation keys].
type LiftMemo = M.Map SpecKey Lifted

-- | The state of the defunctionalization monad.
data DefState = DefState
  { stateValBinds :: [ValBind],
    stateNameSource :: VNameSource,
    stateLiftMemo :: LiftMemo
  }

-- | Defunctionalization monad. The Reader environment holds the top-level
-- bindings and the disjoint local environment, which is what closures capture.
newtype DefM a
  = DefM (ReaderT (M.Map VName Global, Env) (State DefState) a)
  deriving
    ( Functor,
      Applicative,
      Monad,
      MonadReader (M.Map VName Global, Env),
      MonadState DefState
    )

instance MonadFreshNames DefM where
  putNameSource src = modify $ \s -> s {stateNameSource = src}
  getNameSource = gets stateNameSource

-- | Run a computation in the defunctionalization monad. Returns the result of
-- the computation, a new name source, and a list of lifted function
-- declarations.
runDefM :: VNameSource -> DefM a -> (a, VNameSource, [ValBind])
runDefM src (DefM m) =
  let (x, s) = runState (runReaderT m mempty) $ DefState mempty src mempty
   in (x, stateNameSource s, reverse $ stateValBinds s)

addValBind :: ValBind -> DefM ()
addValBind vb = modify $ \s -> s {stateValBinds = vb : stateValBinds s}

-- | The function lifted for the given specialisation, if any (see 'LiftMemo').
lookupLift :: SpecKey -> DefM (Maybe Lifted)
lookupLift key = gets $ M.lookup key . stateLiftMemo

-- | Record the function lifted for a specialisation (see 'LiftMemo').
insertLift :: SpecKey -> Lifted -> DefM ()
insertLift key v =
  modify $ \s -> s {stateLiftMemo = M.insert key v $ stateLiftMemo s}

-- | Eta-expand a variable bound to a function into a closure. All
-- eta-expansions of a variable have the same identity, so they share their
-- specialisations; the closure environment captures the variable if it is
-- local.
etaExpandVar :: QualName VName -> StructType -> DefM (Exp, StaticVal)
etaExpandVar qn t = do
  let e = Var qn (Info t) mempty
  (params, body, ret) <- etaExpand t e
  defuncFun (FunId (OriginEta (qualLeaf qn)) 0) mempty (NE.fromList params) body ret

-- | Create a new top-level function with the given name, return type, size
-- parameters, parameters, and body.
liftValDec :: VName -> ResRetType -> [VName] -> [Pat ParamType] -> Exp -> DefM ()
liftValDec fname ret dims pats body = do
  ret' <- existentialRet dims pats ret
  addValBind $
    ValBind
      { valBindEntryPoint = Nothing,
        valBindName = fname,
        valBindNameLoc = mempty,
        valBindRetDecl = Nothing,
        valBindRetType = Info ret',
        valBindTypeParams = map (`TypeParamDim` mempty) dims,
        valBindParams = pats,
        valBindBody = body,
        valBindDoc = Nothing,
        valBindAttrs = [AttrAtom (AtomName "inline") mempty],
        valBindLocation = mempty
      }

-- | The return type of a top-level function with the given size parameters and
-- parameters, in which the sizes bound neither by these nor globally are
-- existential.
--
-- FIXME: this pass is still not correctly size-preserving, so forget those
-- return sizes that we forgot to propagate along the way. Hopefully the
-- internaliser is conservative and will insert reshapes...
existentialRet :: [VName] -> [Pat ParamType] -> ResRetType -> DefM ResRetType
existentialRet dims pats (RetType ret_dims ret) = do
  globals <- asks $ M.keysSet . fst
  let bound = globals <> S.fromList (dims <> foldMap patNames pats <> ret_dims)
      unbound = filter (`S.notMember` bound) $ S.toList $ fvVars $ freeInType ret
  pure $ RetType (unbound <> ret_dims) ret

-- | Looks up the associated static value for a given name in the environment.
lookupVar :: StructType -> VName -> DefM StaticVal
lookupVar t x = do
  (globals, env) <- ask
  pure $ case (M.lookup x env, M.lookup x globals) of
    (Just sv, _) -> sv
    (_, Just (Global dims sv_t (Just sv))) -> instStaticVal dims t sv_t sv
    (_, Just (Global _ _ Nothing)) ->
      error $ "lookupVar: static value of " <> prettyString x <> " not yet known"
    _
      | isIntrinsic x -> IntrinsicSV
      | otherwise -> error $ "lookupVar: unbound " <> prettyString x

-- | The sizes of the arrays in a type, which excludes sizes that occur only in
-- function types.
arraySizes :: StructType -> S.Set VName
arraySizes (Scalar Arrow {}) = mempty
arraySizes (Scalar (Record fields)) = foldMap arraySizes fields
arraySizes (Scalar (Sum cs)) = foldMap (foldMap arraySizes) cs
arraySizes (Scalar (TypeVar _ _ targs)) = foldMap onArg targs
  where
    onArg (TypeArgDim d) = fvVars $ freeInExp d
    onArg (TypeArgType t) = arraySizes t
arraySizes (Scalar Prim {}) = mempty
arraySizes (Array _ shape t) =
  arraySizes (Scalar t) <> foldMap (fvVars . freeInExp) (shapeDims shape)

-- | Map the sizes of the first type to the corresponding sizes of the second.
dimMapping ::
  (Monoid o) =>
  TypeBase Size o ->
  TypeBase Size o ->
  M.Map VName SizeSubst
dimMapping t1 t2 = execState (matchDims f t1 t2) mempty
  where
    f (_, bound) d1@(Var v _ _) d2
      | Just s <- dimSubst (S.fromList bound) d2 = d1 <$ modify (M.insert (qualLeaf v) s)
    f _ d1 _ = pure d1

-- | Combine the original type of an expression with the type of its
-- defunctionalised form: the array shapes come from the original type, which
-- may contain additional information (e.g., shape restrictions from a type
-- annotation), and the representation of functions from the defunctionalised
-- type.
combineTypeShapes ::
  (Monoid o) =>
  TypeBase Size o ->
  TypeBase Size o ->
  TypeBase Size o
combineTypeShapes (Scalar (Record ts1)) (Scalar (Record ts2))
  | M.keys ts1 == M.keys ts2 =
      Scalar $ Record $ M.intersectionWith combineTypeShapes ts1 ts2
combineTypeShapes (Scalar (Sum cs1)) (Scalar (Sum cs2))
  | M.keys cs1 == M.keys cs2 =
      Scalar $ Sum $ M.intersectionWith (zipWith combineTypeShapes) cs1 cs2
combineTypeShapes (Scalar (TypeVar o v targs1)) (Scalar (TypeVar _ _ targs2)) =
  Scalar $ TypeVar o v $ zipWith f targs1 targs2
  where
    f (TypeArgType t1) (TypeArgType t2) = TypeArgType (combineTypeShapes t1 t2)
    f targ _ = targ
combineTypeShapes (Array o shape1 et1) (Array _ _shape2 et2) =
  arrayOfWithAliases
    o
    shape1
    (combineTypeShapes (setMode (Scalar et1) o) (setMode (Scalar et2) o))
combineTypeShapes _ t = t

-- | Instantiate the static value of a polymorphic top-level binding at a use
-- site, by replacing its size parameters with the sizes at the use site.
instStaticVal :: [VName] -> StructType -> StructType -> StaticVal -> StaticVal
instStaticVal dims t sv_t =
  mapSVSizes $ substFun $ M.filterWithKey (\k _ -> k `elem` dims) $ dimMapping sv_t t

-- | Construct the closure of a function from its identity and its definition:
-- parameters, body, and return type. The map renames free sizes of the
-- definition to sizes of the current scope, where they differ.
defuncFun ::
  FunId ->
  M.Map VName SizeSubst ->
  NE.NonEmpty (Pat ParamType) ->
  Exp ->
  ResRetType ->
  DefM (Exp, StaticVal)
defuncFun fid known pats e0 ret = do
  -- The free variables of the definition, including the sizes in the types of
  -- all its subexpressions.
  let free = fvVars $ freeInExpAndTypes $ Lambda (NE.toList pats) e0 Nothing (Info ret) mempty
      image = substFun known . SubstNamed
      imageVar v = case image v of
        SubstNamed v' -> Just v'
        SubstConst {} -> Nothing
      names = S.toList free

  -- The names that stand for local variables are captured...
  (globals, locals) <- ask
  let captured = M.fromList $ flip mapMaybe names $ \v -> do
        v' <- imageVar v
        (v,) . (v',) <$> M.lookup v' locals

  -- ...except the sizes of arrays in the closure or the parameter, which become
  -- free sizes and ultimately size parameters.
  let sizes_of_arrays =
        foldMap (arraySizes . structTypeFromSV . snd) captured
          <> S.fromList (mapMaybe imageVar $ S.toList $ arraySizes $ patternStructType $ NE.head pats)
      closure = M.filter ((`S.notMember` sizes_of_arrays) . fst) captured
      (fields, env) = second M.fromList . unzip $ map closureField $ M.toList closure
      -- The other free variables are globals (as all top-level names are; see
      -- Note [Lifting and recursion]), intrinsics, and sizes.
      sizes =
        filter (not . isIntrinsic) . S.toList $
          free `S.difference` (M.keysSet closure <> M.keysSet globals)

  -- The closure environment is expressed in fresh sizes.
  let env_sizes = nubOrd $ foldMap svSizes env
  env_params <- mapM newName env_sizes
  let env' = M.map (renameSVSizes $ zip env_sizes env_params) env

  pure
    ( RecordLit fields mempty,
      LambdaSV
        (Fun fid (sizes <> env_params) pats ret e0 env')
        (map image sizes <> map SubstNamed env_sizes)
    )
  where
    -- A variable is captured under the name the function uses for it.
    closureField (vn, (v, sv)) =
      ( RecordFieldExplicit
          (L noLoc (closureFieldName vn))
          (Var (qualName v) (Info (structTypeFromSV sv)) mempty)
          mempty,
        (vn, sv)
      )

-- | Defunctionalization of an expression. Returns the residual expression and
-- the associated static value in the defunctionalization monad.
defuncExp :: Exp -> DefM (Exp, StaticVal)
defuncExp e@Literal {} = pure $ firstOrder e
defuncExp e@IntLit {} = pure $ firstOrder e
defuncExp e@FloatLit {} = pure $ firstOrder e
defuncExp e@StringLit {} = pure $ firstOrder e
defuncExp (Parens e loc) = first (`Parens` loc) <$> defuncExp e
defuncExp (QualParens qn e loc) = first (\e' -> QualParens qn e' loc) <$> defuncExp e
defuncExp (TupLit es loc) = do
  (es', svs) <- mapAndUnzipM defuncExp es
  pure (TupLit es' loc, RecordSV $ tupleFields svs)
defuncExp (RecordLit fs loc) = do
  (fs', names_svs) <- mapAndUnzipM defuncField fs
  pure (RecordLit fs' loc, RecordSV $ M.fromList names_svs)
  where
    defuncField (RecordFieldExplicit vn e loc') = do
      (e', sv) <- defuncExp e
      pure (RecordFieldExplicit vn e' loc', (unLoc vn, sv))
    defuncField RecordFieldImplicit {} =
      error "defuncExp: unexpected implicit record field."
defuncExp e@ArrayVal {} = pure $ firstOrder e
defuncExp (ArrayLit es t loc) = do
  es' <- mapM defuncExp' es
  pure $ firstOrder $ ArrayLit es' t loc
defuncExp (AppExp (Range e1 me incl loc) res) = do
  e1' <- defuncExp' e1
  me' <- mapM defuncExp' me
  incl' <- mapM defuncExp' incl
  pure $ firstOrder $ AppExp (Range e1' me' incl' loc) res
defuncExp (Var qn (Info t) loc) = do
  sv <- lookupVar (toStruct t) (qualLeaf qn)
  case sv of
    -- A top-level function or intrinsic used as a value is eta-expanded.
    TopFun {} -> etaExpandVar qn $ toStruct t
    IntrinsicSV -> etaExpandVar qn $ toStruct t
    _ ->
      pure (Var qn (Info (structTypeFromSV sv)) loc, sv)
defuncExp (Hole (Info t) loc)
  | orderZero t = pure $ firstOrder $ Hole (Info t) loc
  | otherwise = defuncExp =<< expandHole t loc
defuncExp (Ascript e0 tydecl loc)
  | orderZero (typeOf e0) = first (\e0' -> Ascript e0' tydecl loc) <$> defuncExp e0
  | otherwise = defuncExp e0
defuncExp (Coerce e0 tydecl t loc)
  | orderZero (typeOf e0) = first (\e0' -> Coerce e0' tydecl t loc) <$> defuncExp e0
  | otherwise = defuncExp e0
defuncExp (AppExp (LetPat sizes pat e1 e2 loc) (Info (AppRes t retext))) = do
  (e1', sv1) <- defuncExp e1
  let (pat', pat_env) = alwaysMatchPat (fmap (toParam Observe) pat) sv1
  (e2', sv2) <-
    localEnv ((pat_env <> envFromDimNames (map sizeName sizes)) <>) $ defuncExp e2
  -- The type of the let is that of the body, with existential sizes for those
  -- that go out of scope. The new type of the body gets the same treatment.
  let t' = mapTypeSizes (substFun $ dimMapping (typeOf e2) t) $ typeOf e2'
  pure (AppExp (LetPat sizes (fmap toStruct pat') e1' e2' loc) (Info (AppRes t' retext)), sv2)
defuncExp (AppExp (LetFun vn _ _ _) _) =
  error $ "defuncExp: Unexpected LetFun: " ++ show vn
defuncExp (AppExp (If e1 e2 e3 loc) res) = do
  e1' <- defuncExp' e1
  (e2', sv) <- defuncExp e2
  e3' <- defuncExp' e3
  pure (AppExp (If e1' e2' e3' loc) res, sv)
defuncExp (AppExp (Apply f args loc) (Info appres)) =
  defuncApply f (fmap (first unInfo) args) appres loc
defuncExp (Negate e0 loc) = first (`Negate` loc) <$> defuncExp e0
defuncExp (Not e0 loc) = first (`Not` loc) <$> defuncExp e0
defuncExp (Lambda pats e0 _ (Info ret) _) = do
  fid <- (`FunId` 0) . OriginFresh <$> newVName "lambda"
  defuncFun fid mempty (NE.fromList pats) e0 ret
-- Earlier passes have turned operator sections into lambdas.
defuncExp OpSection {} = error "defuncExp: unexpected operator section."
defuncExp OpSectionLeft {} = error "defuncExp: unexpected operator section."
defuncExp OpSectionRight {} = error "defuncExp: unexpected operator section."
defuncExp UpdateSection {} = error "defuncExp: unexpected projection section."
defuncExp (AppExp (Loop sparams pat loopinit form e3 loc) res) = do
  (e1', sv1) <- defuncExp $ loopInitExp loopinit
  let bindPat = ((snd (alwaysMatchPat pat sv1) <> envFromDimNames sparams) <>)
  (form', bindForm) <- case form of
    For v e2 -> do
      e2' <- defuncExp' e2
      pure (For v e2', M.insert (identName v) (dynamic $ unInfo $ identType v))
    ForIn pat2 e2 -> do
      e2' <- defuncExp' e2
      pure (ForIn pat2 e2', (envFromPat (fmap (toParam Observe) pat2) <>))
    While e2 -> do
      e2' <- localEnv bindPat $ defuncExp' e2
      pure (While e2', id)
  (e3', sv) <- localEnv (bindForm . bindPat) $ defuncExp e3
  pure (AppExp (Loop sparams pat (LoopInitExplicit e1') form' e3' loc) res, sv)
defuncExp e@(AppExp BinOp {} _) =
  error $ "defuncExp: unexpected binary operator: " ++ prettyString e
defuncExp (Project vn e0 tp@(Info tp') loc) = do
  (e0', sv0) <- defuncExp e0
  case sv0 of
    RecordSV svs -> case M.lookup vn svs of
      Just sv -> pure (Project vn e0' (Info $ structTypeFromSV sv) loc, sv)
      Nothing -> error "Invalid record projection."
    Dynamic _ -> pure (Project vn e0' tp loc, dynamic tp')
    _ -> error $ "Projection of an expression with static value " ++ show sv0
defuncExp (AppExp LetWith {} _) =
  error "defuncExp: unexpected LetWith"
defuncExp (AppExp (Index e0 idxs loc) res) = do
  e0' <- defuncExp' e0
  idxs' <- mapM defuncDimIndex idxs
  pure $ firstOrder $ AppExp (Index e0' idxs' loc) res

-- Note that we might change the type of the record field here.  This
-- is not permitted in the type checker due to problems with type
-- inference, but it actually works fine.
defuncExp (Update e1 steps e2 t loc) = do
  (e1', sv1) <- defuncExp e1
  (e2', sv2) <- defuncExp e2
  steps' <- mapM defuncStep steps
  let sv' = updateStatic sv1 steps sv2
  pure (Update e1' steps' e2' t loc, sv')
  where
    defuncStep (UpdateStepField f) =
      pure $ UpdateStepField f
    defuncStep (UpdateStepSlice idxs) =
      UpdateStepSlice <$> mapM defuncDimIndex idxs

    updateStatic _ [] newv = newv
    updateStatic (RecordSV fs) (UpdateStepField f : rest) newv =
      case M.lookup f fs of
        Just old -> RecordSV $ M.insert f (updateStatic old rest newv) fs
        Nothing -> error "Invalid record projection."
    updateStatic (Dynamic t'@(Scalar Record {})) steps0 newv =
      updateStatic (svFromType t') steps0 newv
    updateStatic cur (UpdateStepSlice _ : _) _ =
      cur
    updateStatic _ _ _ =
      error "defuncExp Update: invalid update."
defuncExp (Assert e1 e2 desc loc) = do
  e1' <- defuncExp' e1
  first (\e2' -> Assert e1' e2' desc loc) <$> defuncExp e2
defuncExp (Constr name es (Info sum_t@(Scalar (Sum all_fs))) loc) = do
  (es', svs) <- mapAndUnzipM defuncExp es
  let sv =
        SumSV name svs $
          name `M.delete` M.map (map (toRes Nonfresh . defuncType)) all_fs
      sum_t' = combineTypeShapes sum_t (structTypeFromSV sv)
  pure (Constr name es' (Info sum_t') loc, sv)
  where
    -- Functions in the types of the other constructors become empty records.
    defuncType (Array o shape t) = Array o shape (defuncScalar t)
    defuncType (Scalar t) = Scalar $ defuncScalar t

    defuncScalar (Record fs) = Record $ M.map defuncType fs
    defuncScalar Arrow {} = Record mempty
    defuncScalar (Sum fs) = Sum $ M.map (map defuncType) fs
    defuncScalar t = t
defuncExp (Constr name _ (Info t) loc) =
  error $
    "Constructor "
      ++ prettyString name
      ++ " given type "
      ++ prettyString t
      ++ " at "
      ++ locStr loc
defuncExp (AppExp (Match e cs loc) res) = do
  (e', sv) <- defuncExp e
  let bad = error $ "No case matches StaticVal\n" <> show sv
  cs' <- fromMaybe bad . NE.nonEmpty . catMaybes <$> mapM (defuncCase sv) (NE.toList cs)
  pure (AppExp (Match e' (fmap fst cs') loc) res, snd $ NE.head cs')
defuncExp (Attr info e loc) = first (\e' -> Attr info e' loc) <$> defuncExp e

-- | Same as 'defuncExp', except it ignores the static value.
defuncExp' :: Exp -> DefM Exp
defuncExp' = fmap fst . defuncExp

defuncCase :: StaticVal -> Case -> DefM (Maybe (Case, StaticVal))
defuncCase sv (CasePat p e loc) =
  forM (matchPat (fmap (toParam Observe) p) sv) $ \(p', env) -> do
    (e', sv') <- localEnv (env <>) $ defuncExp e
    pure (CasePat (toStruct <$> p') e' loc, sv')

-- | Defunctionalize an argument to an intrinsic, where a function must remain a
-- lambda: eta-expand it if necessary, and defunctionalize its body.
defuncSoacExp :: Exp -> DefM Exp
defuncSoacExp (Parens e loc) =
  Parens <$> defuncSoacExp e <*> pure loc
defuncSoacExp (Lambda params e0 decl tp loc) = do
  e0' <- localEnv (foldMap envFromPat params <>) $ defuncSoacExp e0
  pure $ Lambda params e0' decl tp loc
defuncSoacExp e
  | Scalar Arrow {} <- typeOf e = defuncSoacExp =<< etaLambda e
  | otherwise = defuncExp' e

-- | Eta-expand an expression of function type into a lambda.
etaLambda :: Exp -> DefM Exp
etaLambda e = do
  (pats, body, ret) <- etaExpand (typeOf e) e
  pure $ Lambda pats body Nothing (Info ret) (srclocOf e)

-- | Eta-expand an expression of the given function type: its parameters, its
-- application to them, and the return type.
etaExpand :: StructType -> Exp -> DefM ([Pat ParamType], Exp, ResRetType)
etaExpand e_t e = do
  (params, ret) <- go mempty $ RetType [] $ toRes Nonfresh e_t
  let args = [(Nothing, Var (qualName x) (Info $ toStruct t) mempty) | Id x (Info t) _ <- params]
  e' <- mkApply e args <$> unRetType ret
  pure (params, e', ret)
  where
    -- The parameters get fresh names, also those that are named in the type.
    go subst (RetType _ (Scalar (Arrow _ p d t1 t2))) = do
      (x, subst') <- case p of
        Named v -> do
          x <- newName v
          pure (x, M.insert v (ExpSubst $ sizeFromName (qualName x) mempty) subst)
        Unnamed -> (,subst) <$> newVName "eta_p"
      let param = Id x (Info $ applySubst (`M.lookup` subst) $ second (const d) t1) mempty
      first (param :) <$> go subst' t2
    go subst t = pure ([], applySubst (`M.lookup` subst) t)

-- | Defunctionalize an indexing of a single array dimension.
defuncDimIndex :: DimIndexBase Info VName -> DefM (DimIndexBase Info VName)
defuncDimIndex (DimFix e1) = DimFix . fst <$> defuncExp e1
defuncDimIndex (DimSlice me1 me2 me3) =
  DimSlice <$> defunc' me1 <*> defunc' me2 <*> defunc' me3
  where
    defunc' = mapM defuncExp'

-- | Bind the given names as sizes.
envFromDimNames :: [VName] -> Env
envFromDimNames = M.fromList . map (,dynamic $ Scalar $ Prim $ Signed Int64)

-- | Defunctionalize a top-level function with the given name, size parameters,
-- parameters, body, and return type. The leading order-zero parameters are
-- kept, along with the size parameters they bind, and the remaining parameters
-- become a closure. Also returns the static value of applying the function to
-- the kept parameters.
defuncLet ::
  VName ->
  [VName] ->
  [Pat ParamType] ->
  Exp ->
  ResRetType ->
  DefM ([VName], [Pat ParamType], Exp, StaticVal)
defuncLet fname dims0 params body ret = go 0 dims0 params
  where
    go i dims (pat : pats)
      | patternOrderZero pat = do
          let bound_by_pat = (`S.member` fvVars (freeInPat pat))
              -- Take care to not include more size parameters than necessary.
              (pat_dims, rest_dims) = partition bound_by_pat dims
              bind = ((envFromPat pat <> envFromDimNames pat_dims) <>)
          (rest_dims', pats', body', sv) <- localEnv bind $ go (i + 1) rest_dims pats
          pure (pat_dims ++ rest_dims', pat : pats', body', sv)
    go i _ ps = do
      (body', sv) <- case NE.nonEmpty ps of
        Nothing -> defuncExp body
        Just ps' -> defuncFun (FunId (OriginBinding fname) i) mempty ps' body ret
      pure ([], [], body', sv)

-- | Prepare the parameters of a top-level function: give their 'anySize's
-- fresh names, as the internaliser expects, and find the sizes that are bound
-- neither by the given names, the parameters, nor globally. These become size
-- parameters.
sizeParams :: S.Set VName -> [Pat ParamType] -> DefM ([VName], [Pat ParamType])
sizeParams bound params = do
  globals <- asks $ M.keysSet . fst
  params' <- instAnySizes params
  let bound' = bound <> globals <> S.fromList (foldMap patNames params')
  pure (S.toList $ fvVars (foldMap freeInPat params') `S.difference` bound', params')

instAnySizes :: (MonadFreshNames m) => [Pat ParamType] -> m [Pat ParamType]
instAnySizes = traverse $ traverse $ bitraverse onDim pure
  where
    onDim d
      | Just _ <- isAnySize d = do
          v <- newVName "size"
          pure $ sizeFromName (qualName v) mempty
    onDim d = pure d

-- | The result of an application with the given return type, whose
-- existential sizes get fresh names.
unRetType :: ResRetType -> DefM AppRes
unRetType (RetType [] t) = pure $ AppRes (toStruct t) []
unRetType (RetType ext t) = do
  ext' <- mapM newName ext
  let extsubst =
        M.fromList . zip ext $
          map (ExpSubst . flip sizeFromName mempty . qualName) ext'
  pure $ AppRes (applySubst (`M.lookup` extsubst) $ toStruct t) ext'

-- | The name of a function lifted from an application of the given function,
-- which includes the name of a named function to make the result slightly more
-- human-readable.
liftedName :: Exp -> Name
liftedName (Var f _ _) = "defunc_" <> baseName (qualLeaf f)
liftedName _ = "defunc"

-- | Lift the application of a function to an argument to a top-level function.
-- Its parameter and return types, and the static value of its result, refer to
-- the given free sizes of the specialisation key by fresh names, so they do not
-- mention the sizes of the current scope. See Note [Specialisation keys].
liftSpecialisation :: Name -> SpecKey -> [VName] -> Fun -> [SizeSubst] -> StaticVal -> DefM Lifted
liftSpecialisation fname_s key key_sizes fun@(Fun fid _ (pat NE.:| rest) ret body env) args arg_sv = do
  lifted_sizes <- mapM newName key_sizes
  let to_lifted = renaming $ zip key_sizes lifted_sizes
      arg_sv' = mapSVSizes to_lifted arg_sv
      sizes = funInst fun $ map to_lifted args
      inst = substFun sizes
      closure_env = M.map (mapSVSizes inst) env
      pat' = fmap (mapTypeSizes inst) pat
      app_ret = mapRetTypeSizes inst $ case rest of
        [] -> ret
        _ -> RetType [] $ second (const Nonfresh) $ funType rest ret

  let (pat'', pat_env) = alwaysMatchPat pat' arg_sv'
  (dims, params) <- sizeParams mempty [envPat closure_env, pat'']
  let env' = pat_env <> envFromDimNames dims <> closure_env

  -- If the result of this application is order-zero, its static value is known
  -- before the body is defunctionalised, so we record the lifted function
  -- first: a recursive occurrence in the body then finds it, rather than
  -- inlining the body again forever. The recorded return type is the declared
  -- one; it is replaced once the type of the body is known. See Note [Lifting
  -- and recursion].
  fname <- newVName fname_s
  when (orderZero $ retType app_ret) $
    insertLift key (fname, lifted_sizes, app_ret, Dynamic $ retType app_ret)

  -- The lifted function computes the body of the function, or a closure for its
  -- remaining parameters.
  (body', sv) <-
    localEnv (const env') $ case NE.nonEmpty rest of
      Nothing -> defuncExp $ substExp sizes body
      Just rest' -> defuncFun (nextFunId fid) sizes rest' body ret

  -- The return type is the declared one, except for the representation of the
  -- functions in it, which comes from the body.
  let lifted_rettype =
        RetType (retDims app_ret) $
          combineTypeShapes (retType app_ret) (resTypeFromSV sv)
  liftValDec fname lifted_rettype dims params body'

  let lifted = (fname, lifted_sizes, lifted_rettype, sv)
  insertLift key lifted
  pure lifted
  where
    nextFunId (FunId v i) = FunId v (i + 1)

defuncApplyFunction :: Exp -> Int -> DefM (Exp, StaticVal)
defuncApplyFunction e@(Var qn (Info t) _) num_args = do
  sv <- lookupVar (toStruct t) (qualLeaf qn)
  case sv of
    TopFun _ | fst (topFunApplied sv) <= num_args -> pure (e, sv)
    IntrinsicSV -> pure (e, IntrinsicSV)
    -- Otherwise, including a partial application of a top-level function, the
    -- function is used as a value.
    _ -> defuncExp e
defuncApplyFunction e _ = defuncExp e

defuncApplyArg ::
  (Name, SrcLoc) ->
  (Exp, StaticVal) ->
  (Maybe VName, Exp) ->
  DefM (Exp, StaticVal)
defuncApplyArg (fname_s, floc) (f', fsv@(LambdaSV fun args)) (argext, arg) = do
  (arg', arg_sv) <- defuncExp arg

  -- Applying this function to this static argument may already have been
  -- lifted; if so, reuse that lifting. This is what terminates recursion, since
  -- a recursive occurrence re-applies the same function to the same static
  -- argument. See Note [Lifting and recursion]. The lifted function refers to
  -- the free sizes of the key by its own names, which we rename to the free
  -- sizes here.
  let (key, key_sizes) = specKey fsv arg_sv
  (lifted, lifted_sizes, lifted_ret, sv) <-
    maybe (liftSpecialisation fname_s key key_sizes fun args arg_sv) pure
      =<< lookupLift key
  let here = zip lifted_sizes key_sizes
      ret = mapRetTypeSizes (renaming here) lifted_ret
      f_t = toStruct $ typeOf f'
      arg_t = toStruct $ typeOf arg'
      pat = NE.head $ funParams fun
      fname_t = foldFunType [toParam Observe f_t, toParam (diet (patternType pat)) arg_t] ret
      fname' = Var (qualName lifted) (Info fname_t) floc
  callret <- unRetType ret
  pure (mkApply fname' [(Nothing, f'), (argext, arg')] callret, renameSVSizes here sv)
defuncApplyArg (fname_s, _) (_, sv) (_, arg) =
  error $
    "defuncApplyArg: cannot apply StaticVal\n"
      <> show sv
      <> "\nFunction name: "
      <> prettyString fname_s
      <> "\nArgument: "
      <> prettyString arg

defuncApply :: Exp -> NE.NonEmpty (Maybe VName, Exp) -> AppRes -> SrcLoc -> DefM (Exp, StaticVal)
defuncApply f args appres loc = do
  (f', f_sv) <- defuncApplyFunction f (length args)
  case f_sv of
    IntrinsicSV
      -- A partially applied intrinsic is eta-expanded.
      | Scalar Arrow {} <- appResType appres ->
          defuncExp =<< etaLambda (AppExp (Apply f (fmap (first Info) args) loc) (Info appres))
      | otherwise -> do
          args' <- fmap (first Info) <$> traverse (traverse defuncSoacExp) args
          pure $ firstOrder $ AppExp (Apply f' args' loc) (Info appres)
    -- A top-level function is applied to its order-zero parameters in place.
    TopFun {} -> do
      let (n, sv) = topFunApplied f_sv
          (args0, args1) = NE.splitAt n args
      args0' <- traverse (traverse defuncExp') args0
      applyArgs (mkApply f' args0' $ AppRes (structTypeFromSV sv) [], sv) args1
    _ -> applyArgs (f', f_sv) $ NE.toList args
  where
    applyArgs fsv =
      fmap (first updateReturn) . foldM (defuncApplyArg (liftedName f, loc)) fsv

    updateReturn (AppExp apply (Info (AppRes ret2 ext2))) =
      let AppRes ret1 ext1 = appres
       in AppExp apply $ Info $ AppRes (combineTypeShapes ret1 ret2) (ext1 <> ext2)
    updateReturn e = e

-- | Replace a hole of higher-order type with an expression in which only holes
-- of first-order type remain.
expandHole :: StructType -> SrcLoc -> DefM Exp
expandHole t@(Scalar Arrow {}) loc = do
  -- A function becomes a lambda whose body is a hole, with any existential
  -- sizes of its result replaced by zero.
  (pats, _, ret) <- etaExpand t $ Hole (Info t) loc
  let zero = ExpSubst $ sizeFromInteger 0 mempty
      body_t = applySubst (`lookup` map (,zero) (retDims ret)) $ toStruct $ retType ret
  pure $ Lambda pats (Hole (Info body_t) loc) Nothing (Info ret) loc
expandHole (Scalar (Record fs)) loc =
  pure $ RecordLit (map field $ M.toList fs) loc
  where
    field (k, t) = RecordFieldExplicit (L noLoc k) (Hole (Info t) loc) loc
expandHole t loc =
  compilerLimitationS $
    "Hole at "
      <> locStr loc
      <> " has a type with a function inside a sum type:\n"
      <> prettyString t

-- | The number of order-zero parameters of a top-level function, and the static
-- value of applying it to them.
topFunApplied :: StaticVal -> (Int, StaticVal)
topFunApplied (TopFun sv) = first (+ 1) $ topFunApplied sv
topFunApplied sv = (0, sv)

-- | The names bound by a first-order pattern.
envFromPat :: Pat ParamType -> Env
envFromPat pat = snd $ alwaysMatchPat pat $ Dynamic $ paramToRes $ patternType pat

-- | The name of the closure record field for a captured variable.
closureFieldName :: VName -> Name
closureFieldName = nameFromText . prettyText

-- | The record pattern that binds the variables of a closure environment.
envPat :: Env -> Pat ParamType
envPat env = RecordPat (map field $ M.toList env) mempty
  where
    field (vn, sv) =
      (L noLoc $ closureFieldName vn, Id vn (Info $ paramTypeFromSV sv) mempty)

-- | Compute the corresponding type for the *representation* of a
-- given static value (not the original possibly higher-order value).
resTypeFromSV :: StaticVal -> ResType
resTypeFromSV (Dynamic tp) =
  tp
resTypeFromSV (LambdaSV fun args) =
  mapTypeSizes (substFun $ funInst fun args) . Scalar . Record $
    M.mapKeys closureFieldName $
      M.map resTypeFromSV $
        funEnv fun
resTypeFromSV (RecordSV fs) = Scalar $ Record $ M.map resTypeFromSV fs
resTypeFromSV TopFun {} =
  error "Tried to get the type from the static value of a top-level function."
resTypeFromSV (SumSV name svs fields) =
  Scalar $ Sum $ M.insert name (map resTypeFromSV svs) fields
resTypeFromSV IntrinsicSV =
  error "Tried to get the type from the static value of an intrinsic."

structTypeFromSV :: StaticVal -> StructType
structTypeFromSV = toStruct . resTypeFromSV

-- | The 'Diet' of the result means something else than the freshness it is
-- converted from: that the function may consume the parameter.  The two agree
-- on what matters, since a function owns what it consumes.
paramTypeFromSV :: StaticVal -> ParamType
paramTypeFromSV = resToParam . resTypeFromSV

-- | Match a pattern with the static value of what it is bound to. Returns the
-- pattern with the types of the defunctionalised value, and the names it binds,
-- or 'Nothing' if the pattern cannot match, which is possible only in a
-- 'Match'.
matchPat :: Pat ParamType -> StaticVal -> Maybe (Pat ParamType, Env)
matchPat pat0 sv0 = runStateT (onPat pat0 sv0) mempty
  where
    onPat (TuplePat ps loc) (RecordSV fs)
      | Just svs <- areTupleFields fs,
        length ps == length svs =
          TuplePat <$> zipWithM onPat ps svs <*> pure loc
    onPat (RecordPat ps loc) (RecordSV fs)
      | S.fromList (map (unLoc . fst) ps) == M.keysSet fs =
          RecordPat <$> traverse (onField fs) ps <*> pure loc
    onPat (PatParens p loc) sv = PatParens <$> onPat p sv <*> pure loc
    onPat (PatAttr attr p loc) sv = PatAttr attr <$> onPat p sv <*> pure loc
    onPat (PatAscription p _ _) sv = onPat p sv
    onPat (Id vn (Info t) loc) sv
      -- The type of a first-order pattern wins out over the static value.
      -- This is important for propagating sizes (but probably reveals a flaw
      -- in our bookkeeping).
      | orderZero t = Id vn (Info t) loc <$ modify (M.insert vn (Dynamic $ paramToRes t))
      | otherwise = Id vn (Info $ comb t $ paramTypeFromSV sv) loc <$ modify (M.insert vn sv)
    onPat p@(Wildcard (Info t) loc) sv
      | orderZero t = pure p
      | otherwise = pure $ Wildcard (Info $ paramTypeFromSV sv) loc
    onPat p@PatLit {} _ = pure p
    onPat (PatConstr c1 (Info t) ps loc) sv@(SumSV c2 svs fs)
      | c1 == c2 = do
          let t' = if orderZero t then t else toParam Observe $ resTypeFromSV sv
          PatConstr c1 (Info t') <$> zipWithM onPat ps svs <*> pure loc
      | c1 `M.member` fs = lift Nothing
    onPat (PatConstr c1 _ ps loc) (Dynamic t@(Scalar (Sum fs)))
      | Just ts <- M.lookup c1 fs =
          PatConstr c1 (Info $ toParam Observe t) <$> zipWithM onPat ps (map svFromType ts) <*> pure loc
    onPat p (Dynamic t@(Scalar Record {})) = onPat p $ svFromType t
    onPat p sv =
      error $ "matchPat: cannot match pattern\n" <> prettyString p <> "\nwith static value\n" <> show sv

    onField fs (L floc f, p) = (L floc f,) <$> onPat p (fs M.! f)

    -- Preserve any original first-order types.
    comb (Scalar Arrow {}) t2 = t2
    comb (Scalar (Record m1)) (Scalar (Record m2)) =
      Scalar $ Record $ M.intersectionWith comb m1 m2
    comb (Scalar (Sum m1)) (Scalar (Sum m2)) =
      Scalar $ Sum $ M.intersectionWith (zipWith comb) m1 m2
    comb t1 _ = t1 -- t1 must be array or prim.

-- | As 'matchPat', for a pattern that always matches.
alwaysMatchPat :: Pat ParamType -> StaticVal -> (Pat ParamType, Env)
alwaysMatchPat pat sv = fromMaybe bad $ matchPat pat sv
  where
    bad = error $ unlines [prettyString pat, "cannot match StaticVal", show sv]

-- | Convert a record (or tuple) type to a record static value. This
-- is used for "unwrapping" tuples and records that are nested in
-- 'Dynamic' static values.
svFromType :: ResType -> StaticVal
svFromType (Scalar (Record fs)) = RecordSV $ M.map svFromType fs
svFromType t = Dynamic t

-- | The static value of a (top-level) binding within the scope of its own
-- definition, used to handle recursion. This is a 'TopFun' for each parameter,
-- ending in a 'Dynamic' for the result.
--
-- This is possible only when the parameters and the result are order-zero, as
-- the static value would otherwise depend on the body. See Note [Lifting and
-- recursion] for why that suffices.
selfSV :: [Pat ParamType] -> ResType -> Maybe StaticVal
selfSV params rettype
  | all patternOrderZero params,
    orderZero rettype =
      Just $ foldr (const TopFun) (Dynamic rettype) params
  | otherwise = Nothing

-- | Bind the name of a top-level binding before it is processed, with its self
-- static value if it is first-order (see 'selfSV'). We register these for all
-- bindings before defunctionalising any of them. The real static value of each
-- binding, added as it is processed, takes precedence over the bindings
-- produced here. See Note [Lifting and recursion].
selfBinding :: ValBind -> M.Map VName Global
selfBinding valbind =
  topBinding valbind $ selfSV (valBindParams valbind) rettype
  where
    Info (RetType _ rettype) = valBindRetType valbind

-- | Defunctionalize a top-level value binding. Returns the
-- transformed result as well as an environment that binds the name of
-- the value binding to the static value of the transformed body.
defuncValBind :: ValBind -> DefM (ValBind, M.Map VName Global)
-- Eta-expand a functional result into further parameters, as the core language
-- is first-order. A recursive binding never has one (see Note [Lifting and
-- recursion]), so this cannot affect the self static values.
defuncValBind valbind
  | Info rettype <- valBindRetType valbind,
    Scalar Arrow {} <- retType rettype = do
      (body_pats, body', rettype') <-
        etaExpand (toStruct $ retType rettype) $ valBindBody valbind
      defuncValBind $
        valbind
          { valBindRetDecl = Nothing,
            valBindRetType = Info rettype',
            valBindParams = valBindParams valbind <> body_pats,
            valBindBody = body',
            valBindDoc = Nothing
          }
defuncValBind valbind@(ValBind _ name _ _ (Info (RetType ret_dims rettype)) tparams params body _ _ _) = do
  when (any isTypeParam tparams) $
    error $
      show name
        ++ " has type parameters, "
        ++ "but the defunctionaliser expects a monomorphic input program."
  (tparams', params', body', sv) <-
    defuncLet name (map typeParamName tparams) params body $
      RetType ret_dims rettype
  (more_tparams, params'') <- sizeParams (S.fromList tparams') params'
  let tparams'' = tparams' ++ more_tparams
      rettype' = combineTypeShapes rettype $ resTypeFromSV sv
  ret' <-
    existentialRet tparams'' params'' . RetType ret_dims $
      if null params' then rettype' `setMode` Nonfresh else rettype'

  pure
    ( valbind
        { valBindRetType = Info ret',
          valBindTypeParams = map (`TypeParamDim` mempty) tparams'',
          valBindParams = params'',
          valBindBody = body'
        },
      topBinding valbind . Just $ foldr (const TopFun) (imposeType sv rettype) params'
    )
  where
    -- The first-order parts of the result have the declared type.
    imposeType Dynamic {} t = Dynamic t
    imposeType (RecordSV fs1) (Scalar (Record fs2)) =
      RecordSV $ M.intersectionWith imposeType fs1 fs2
    imposeType sv _ = sv

-- | Defunctionalize a list of top-level declarations.
defuncVals :: [ValBind] -> DefM ()
defuncVals binds =
  local (first (self_env <>)) $ go binds
  where
    self_env = foldMap selfBinding binds
    go [] = pure ()
    go (valbind : ds) = do
      (valbind', env) <- defuncValBind valbind
      addValBind valbind'
      local (first (env <>)) $ go ds

{-# NOINLINE transformProg #-}

-- | Transform a list of top-level value bindings. May produce new
-- lifted function definitions, which are placed in front of the
-- resulting list of declarations.
transformProg :: (MonadFreshNames m) => [ValBind] -> m [ValBind]
transformProg decs = modifyNameSource $ \namesrc ->
  let ((), namesrc', decs') = runDefM namesrc $ defuncVals decs
   in (decs', namesrc')

-- Note [Lifting and recursion]
--
-- Defunctionalisation works by static interpretation. Applying a higher-order
-- function ('defuncApplyArg' on a 'LambdaSV') is specialised by inlining the
-- function body with its static (function-valued) argument substituted in, and
-- lifting the result to a fresh top-level function. To avoid generating an
-- infinite number of lifted functions in the recursive case, we memoise these
-- lifted functions by a fairly complicated mechanism.
--
-- The specialisation a given step produces is fully determined by the function
-- ('LambdaSV') together with the 'StaticVal' of the argument it is applied to.
-- Everything that varies at runtime (the captured values) is passed in the
-- closure, not baked into the lifted function. So we memoise ('LiftMemo') the
-- lifted function under exactly the LambdaSV/StaticVal pair, and reuse it
-- whenever the same function is applied to the same static argument again, even
-- when the closure differs. This deduplicates lifted functions, and it
-- terminates recursion, since a recursive occurrence re-applies the same
-- function to a statically identical argument (order-zero arguments have the
-- same 'StaticVal' regardless of their runtime value), so it hits the memo and
-- becomes a call to the function being lifted rather than another round of
-- inlining.
--
-- This holds for sizes too: a recursive call may change the sizes of its
-- arguments, but the key does not depend on which sizes they are, only on which
-- of them are equal (see Note [Specialisation keys]).
--
-- Note that this means a program whose recursion is not statically resolvable
-- (e.g., an indirect recursive call, or one that passes a *different* function
-- at each step such as `go (\x -> g x) n = ... go (\x -> g (g x)) (n-1)`)
-- produces ever-changing keys and would result in nonterminating
-- defunctionalisation. This is why Futhark's type system rejects such programs.
--
-- One subtlety remains, in the order in which the memo is filled. A curried
-- application applies one parameter per step; the step whose result is
-- order-zero defunctionalises the body of the function, which may contain the
-- recursive occurrence. That entry must therefore be recorded _before_ the body
-- is defunctionalised, using the declared (order-zero) return type and a
-- 'Dynamic' static value; it is replaced with the refined return type and real
-- static value once the body is lifted. The earlier (function-typed) steps are
-- recorded *after* lifting, since their residual 'StaticVal' - which a memo hit
-- must return so application can continue - is not known until then. This is
-- sound because those earlier steps are all processed before the order-zero
-- step (the body is innermost), so they are in the memo by the time the body's
-- recursive occurrence looks for them.
--
-- Another problem is scoping. Recursion is resolved by name. All top-level
-- names are bound before any binding is defunctionalised, as 'defuncFun'
-- assumes that free names of a closure that are neither local nor global are
-- sizes. Their static values are not necessarily correct immediately, as
-- 'defuncVals' processes bindings in order, so a body being defunctionalised
-- can only see the final static value of everything it refers to. Lambda
-- lifting is the only thing that breaks this as it can introduce mutual
-- recursion (this is not allowed in the source language).
--
-- Whether this is a problem depends on the lifted function:
--
-- - A higher-order function is not defunctionalised where it is defined, but
--   rather when it is applied, which is necessarily from a later binding. By
--   then the binding it refers to has been processed, and nothing more is
--   needed.
--
-- - A first-order function is defunctionalised eagerly, and so does need the
--   static value of a binding that has not been processed yet. 'selfBinding'
--   provides it up front, which 'selfSV' can derive from the signature alone
--   when the parameters and the result are order-zero.
--
-- The type rules ensure the result of a recursive binding is always order-zero,
-- which is crucial for making this work.
--
-- A binding with a higher-order parameter thus needs no self static value. The
-- type checker requires a recursive application to pass higher-order parameters
-- unchanged, so a lifted function containing the recursive occurrence must
-- capture the function-typed parameter, which makes it higher-order itself,
-- hitting the first case above.

-- Note [Specialisation keys]
--
-- A function value ('LambdaSV') is a t'Fun' and the sizes of the current scope
-- that the free sizes of the t'Fun' stand for. These are the free sizes of its
-- definition (parameters, return type and body) and of its closure environment,
-- and can be seen as size parameters. Moving a function value to another scope
-- - instantiating a polymorphic top-level binding ('instStaticVal'), or
-- translating the result of a lifted function to its call site - renames the
-- sizes they stand for, or replaces them by constants.
--
-- 'defuncFun' constructs the t'Fun' when it constructs the closure. The closure
-- environment is expressed in fresh sizes, so its free sizes are not those of
-- the current scope. A size whose value cannot be recovered from the shape of
-- an array in the closure or the parameter is captured as a value in the
-- closure, under the name the function uses for it, and is then not free.
--
-- The memo key ('SpecKey') of applying a function to an argument identifies the
-- function by its 'FunId', which describes where it comes from, and how many of
-- its parameters have been applied. Two eta-expansions of the same variable
-- share an identity, while every lambda gets a fresh one. The parameter and
-- return types are part of the key, as the identity of an eta-expansion does
-- not determine them. Free sizes are identified by position: those of a t'Fun'
-- in its list, and those of the key in order of occurrence. Two equal keys thus
-- differ only in a renaming of their free sizes.
--
-- The lifted function ('liftSpecialisation') refers to the free sizes of the
-- key by fresh names, which each call site renames to its own sizes. Its body
-- is the body of the t'Fun' with its free sizes replaced by these fresh names,
-- which cannot capture a name.
