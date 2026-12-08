-- | Type checker building blocks that do not involve unification.
module Language.Futhark.TypeChecker.Types
  ( checkTypeExp,
    renameRetType,
    typeParamToArg,
    Subst (..),
    substFromAbbr,
    TypeSubs,
    Substitutable (..),
    substTypesAny,
    substTyVars,

    -- * Witnesses
    mustBeExplicitInType,
    mustBeExplicitInBinding,
    determineSizeWitnesses,
  )
where

import Control.Monad
import Control.Monad.Identity
import Control.Monad.State
import Data.Bifunctor
import Data.List qualified as L
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as S
import Futhark.Util (nubOrd)
import Futhark.Util.Pretty
import Language.Futhark
import Language.Futhark.Traversals
import Language.Futhark.TypeChecker.Monad

mustBeExplicitAux :: StructType -> M.Map VName Bool
mustBeExplicitAux t =
  execState (traverseDims onDim t) mempty
  where
    onDim bound _ (Var d _ _)
      | qualLeaf d `S.member` bound =
          modify $ \s -> M.insertWith (&&) (qualLeaf d) False s
    onDim _ PosImmediate (Var d _ _) =
      modify $ \s -> M.insertWith (&&) (qualLeaf d) False s
    onDim _ _ e =
      modify $ flip (S.foldr (\v -> M.insertWith (&&) v True)) $ fvVars $ freeInExp e

-- | Determine which of the sizes in a type are used as sizes outside
-- of functions in the type, and which are not.  The former are said
-- to be "witnessed" by this type, while the latter are not.  In
-- practice, the latter means that the actual sizes must come from
-- somewhere else.
determineSizeWitnesses :: StructType -> (S.Set VName, S.Set VName)
determineSizeWitnesses t =
  bimap (S.fromList . M.keys) (S.fromList . M.keys) $
    M.partition not $
      mustBeExplicitAux t

-- | Figure out which of the sizes in a binding type must be passed
-- explicitly, because their first use is as something else than just
-- an array dimension.
mustBeExplicitInBinding :: StructType -> S.Set VName
mustBeExplicitInBinding bind_t =
  let (ts, ret) = unfoldFunType bind_t
      alsoRet = M.unionWith (&&) $ M.fromList $ map (,True) (S.toList (fvVars (freeInType ret)))
   in S.fromList $ M.keys $ M.filter id $ alsoRet $ L.foldl' onType mempty $ map (toStruct . snd) ts
  where
    onType uses t = uses <> mustBeExplicitAux t -- Left-biased union.

-- | Figure out which of the sizes in a parameter type must be passed
-- explicitly, because their first use is as something else than just
-- an array dimension.
mustBeExplicitInType :: StructType -> S.Set VName
mustBeExplicitInType = snd . determineSizeWitnesses

-- | Ensure that the dimensions of the RetType are unique by
-- generating new names for them.  This is to avoid name capture.
renameRetType :: (MonadTypeChecker m) => ResRetType -> m ResRetType
renameRetType (RetType dims st)
  | dims /= mempty = do
      dims' <- mapM newName dims
      let mkSubst = ExpSubst . flip sizeFromName mempty . qualName
          m = M.fromList . zip dims $ map mkSubst dims'
          st' = applySubst (`M.lookup` m) st
      pure $ RetType dims' st'
  | otherwise =
      pure $ RetType dims st

-- | Apart from checking, also creates names for anonymous sizes and for the
-- existential sizes of type abbreviations. Returns two lists of sizes, and
-- existentials in the ResRetType:
--
-- 1. Sizes occurring in parameter types of function types, whether anonymous or
--    explicitly quantified. This is the the "existentials bubble out to the
--    enclosing arrow" logic.
--
-- 2. Anonymous sizes elsewhere, except in return types of function types,
--    which are quantified by the function type itself.
--
-- 3. Sizes quantified explicitly outside of function types, directly or by a
--    type abbreviation, which are the existential sizes of the ResRetType.
evalTypeExp ::
  (MonadTypeChecker m, Pretty df) =>
  (df -> m Exp) ->
  TypeExp df VName ->
  m (TypeExp Exp VName, [VName], [VName], ResRetType, Liftedness)
evalTypeExp _ (TEVar name loc) = do
  (ps, t, l) <- lookupType name
  t' <- renameRetType $ toResRet Nonfresh t
  case ps of
    [] -> pure (TEVar name loc, [], [], t', l)
    _ ->
      typeError loc mempty $
        "Type constructor"
          <+> dquotes (hsep (pretty name : map pretty ps))
          <+> "used without any arguments."
--
evalTypeExp df (TEParens te loc) = do
  (te', svars, anon, ts, ls) <- evalTypeExp df te
  pure (TEParens te' loc, svars, anon, ts, ls)
--
evalTypeExp df (TETuple ts loc) = do
  (ts', svars, anon, ts_s, ls) <- L.unzip5 <$> mapM (evalTypeExp df) ts
  pure
    ( TETuple ts' loc,
      mconcat svars,
      mconcat anon,
      RetType (foldMap retDims ts_s) $ Scalar $ tupleRecord $ map retType ts_s,
      L.foldl' max Unlifted ls
    )
--
evalTypeExp df t@(TERecord fs loc) = do
  -- Check for duplicate field names.
  let field_names = map fst fs
  unless (L.sort field_names == L.sort (nubOrd field_names)) $
    typeError loc mempty $
      "Duplicate record fields in" <+> pretty t <> "."

  checked <- traverse (evalTypeExp df) $ M.fromList fs
  let fs' = fmap (\(x, _, _, _, _) -> x) checked
      fs_svars = foldMap (\(_, y, _, _, _) -> y) checked
      fs_anon = foldMap (\(_, _, a, _, _) -> a) checked
      ts_s = fmap (\(_, _, _, z, _) -> z) checked
      ls = fmap (\(_, _, _, _, v) -> v) checked
  pure
    ( TERecord (M.toList fs') loc,
      fs_svars,
      fs_anon,
      RetType (foldMap retDims ts_s) . Scalar . Record $
        M.mapKeys unLoc $
          M.map retType ts_s,
      L.foldl' max Unlifted ls
    )
--
evalTypeExp df (TEArray d t loc) = do
  (d_anon, d', d'') <- checkSizeExp d
  (t', svars, anon, RetType dims st, l) <- evalTypeExp df t
  case (l, arrayOfWithAliases Nonfresh (Shape [d'']) st) of
    (Unlifted, st') ->
      pure
        ( TEArray d' t' loc,
          svars,
          d_anon ++ anon,
          RetType dims st',
          Unlifted
        )
    (SizeLifted, _) ->
      typeError loc mempty $
        "Cannot create array with elements of size-lifted type"
          <+> dquotes (pretty t)
          <+> "(might cause irregular array)."
    (Lifted, _) ->
      typeError loc mempty $
        "Cannot create array with elements of lifted type"
          <+> dquotes (pretty t)
          <+> "(might contain function)."
  where
    checkSizeExp (SizeExpAny dloc) = do
      dv <- newTypeName "d"
      pure ([dv], SizeExpAny dloc, sizeFromName (qualName dv) dloc)
    checkSizeExp (SizeExp e dloc) = do
      e' <- df e
      pure ([], SizeExp e' dloc, e')
--
evalTypeExp df (TEStar t loc) = do
  (t', svars, anon, RetType dims st, l) <- evalTypeExp df t
  unless (mayContainArray st) $
    warn loc $
      "The star in" <+> dquotes (pretty st) <+> "has no effect."
  pure (TEStar t' loc, svars, anon, RetType dims $ st `setMode` Fresh, l)
  where
    mayContainArray (Scalar Prim {}) = False
    mayContainArray Array {} = True
    mayContainArray (Scalar (Record fs)) = any mayContainArray fs
    mayContainArray (Scalar TypeVar {}) = True
    mayContainArray (Scalar Arrow {}) = False
    mayContainArray (Scalar (Sum cs)) = (any . any) mayContainArray cs
--
evalTypeExp df (TEArrow (Just v) t1 t2 loc) = do
  (t1', svars1, anon1, RetType dims1 st1, _) <- evalTypeExp df t1
  bindVal v (BoundV [] $ toStruct st1) $ do
    (t2', svars2, anon2, RetType dims2 st2, _) <- evalTypeExp df t2
    pure
      ( TEArrow (Just v) t1' t2' loc,
        svars1 ++ anon1 ++ dims1 ++ svars2,
        [],
        RetType [] $ Scalar $ Arrow Nonfresh (Named v) (diet $ resToParam st1) (toStruct st1) (RetType (dims2 ++ anon2) st2),
        Lifted
      )
--
evalTypeExp df (TEArrow Nothing t1 t2 loc) = do
  (t1', svars1, anon1, RetType dims1 st1, _) <- evalTypeExp df t1
  (t2', svars2, anon2, RetType dims2 st2, _) <- evalTypeExp df t2
  pure
    ( TEArrow Nothing t1' t2' loc,
      svars1 ++ anon1 ++ dims1 ++ svars2,
      [],
      RetType [] . Scalar $
        Arrow Nonfresh Unnamed (diet $ resToParam st1) (toStruct st1) $
          RetType (dims2 ++ anon2) st2,
      Lifted
    )
--
evalTypeExp df (TEDim dims t loc) = do
  bindDims dims $ do
    (t', svars, anon, RetType t_dims st, l) <- evalTypeExp df t
    let (witnessed, _) = determineSizeWitnesses $ toStruct st
    case L.find (`S.notMember` witnessed) dims of
      Just d ->
        typeError loc mempty . withIndexLink "unused-existential" $
          "Existential size "
            <> dquotes (prettyName d)
            <> " not used as array size."
      Nothing ->
        pure
          ( TEDim dims t' loc,
            svars,
            anon,
            RetType (dims ++ t_dims) st,
            max l SizeLifted
          )
  where
    bindDims [] m = m
    bindDims (d : ds) m =
      bindVal d (BoundV [] $ Scalar $ Prim $ Signed Int64) $ bindDims ds m
--
evalTypeExp df t@(TESum cs loc) = do
  let constructors = map fst cs
  unless (L.sort constructors == L.sort (nubOrd constructors)) $
    typeError loc mempty $
      "Duplicate constructors in" <+> pretty t

  unless (length constructors < 256) $
    typeError loc mempty "Sum types must have less than 256 constructors."

  checked <- (traverse . traverse) (evalTypeExp df) $ M.fromList cs
  let cs' = (fmap . fmap) (\(x, _, _, _, _) -> x) checked
      cs_svars = (foldMap . foldMap) (\(_, y, _, _, _) -> y) checked
      cs_anon = (foldMap . foldMap) (\(_, _, a, _, _) -> a) checked
      ts_s = (fmap . fmap) (\(_, _, _, z, _) -> z) checked
      ls = (concatMap . fmap) (\(_, _, _, _, v) -> v) checked
  pure
    ( TESum (M.toList cs') loc,
      cs_svars,
      cs_anon,
      RetType (foldMap (foldMap retDims) ts_s) $
        Scalar $
          Sum $
            M.map (map retType) ts_s,
      L.foldl' max Unlifted ls
    )
evalTypeExp df ote@TEApply {} = do
  (tname, tname_loc, targs) <- rootAndArgs ote
  (ps, tname_t, l) <- lookupType tname
  RetType t_dims t <- renameRetType $ toResRet Nonfresh tname_t
  if length ps /= length targs
    then
      typeError tloc mempty $
        "Type constructor"
          <+> dquotes (pretty tname)
          <+> "requires"
          <+> pretty (length ps)
          <+> "arguments, but provided"
          <+> pretty (length targs)
          <> "."
    else do
      (targs', anon, dims, substs, targs_ls) <-
        L.unzip5 <$> zipWithM checkArgApply ps targs
      pure
        ( foldl (\x y -> TEApply x y tloc) (TEVar tname tname_loc) targs',
          [],
          mconcat anon,
          RetType (t_dims ++ mconcat dims) $
            applySubst (`M.lookup` mconcat substs) t,
          -- XXX: this is an overapproximation of the liftedness in case one of
          -- these type parameters is a phantom type.
          maximum $ l : targs_ls
        )
  where
    tloc = srclocOf ote

    rootAndArgs (TEVar qn loc) = pure (qn, loc, [])
    rootAndArgs (TEApply op arg _) = do
      (op', loc, args) <- rootAndArgs op
      pure (op', loc, args ++ [arg])
    rootAndArgs te' =
      typeError (srclocOf te') mempty $
        "Type" <+> dquotes (pretty te') <+> "is not a type constructor."

    checkSizeExp (SizeExp e dloc) = do
      e' <- df e
      pure
        ( TypeArgExpSize (SizeExp e' dloc),
          [],
          ExpSubst e'
        )
    checkSizeExp (SizeExpAny loc) = do
      d <- newTypeName "d"
      pure
        ( TypeArgExpSize (SizeExpAny loc),
          [d],
          ExpSubst $ sizeFromName (qualName d) loc
        )

    checkArgApply (TypeParamDim pv _) (TypeArgExpSize d) = do
      (d', anon, subst) <- checkSizeExp d
      pure (d', anon, [], M.singleton pv subst, Unlifted)
    checkArgApply (TypeParamType _ pv _) (TypeArgExpType te) = do
      (te', svars, anon, RetType dims st, te_l) <- evalTypeExp df te
      pure
        ( TypeArgExpType te',
          svars ++ anon,
          dims,
          M.singleton pv $ Subst [] $ RetType [] $ toStruct st,
          te_l
        )
    checkArgApply p a =
      typeError tloc mempty $
        "Type argument"
          <+> pretty a
          <+> "not valid for a type parameter"
          <+> pretty p
          <> "."

-- | Check a type expression, producing the checked expression, the sizes and
-- elaborated type described for 'evalTypeExp', and the liftedness of the
-- type.
checkTypeExp ::
  (MonadTypeChecker m, Pretty df) =>
  (df -> m Exp) ->
  TypeExp df VName ->
  m (TypeExp Exp VName, [VName], [VName], ResRetType, Liftedness)
checkTypeExp = evalTypeExp

-- | Construct a type argument corresponding to a type parameter.
typeParamToArg :: TypeParam -> StructTypeArg
typeParamToArg (TypeParamDim v ploc) =
  TypeArgDim $ sizeFromName (qualName v) ploc
typeParamToArg (TypeParamType _ v _) =
  TypeArgType $ Scalar $ TypeVar mempty (qualName v) []

-- | A type substitution may be a substitution or a yet-unknown
-- substitution (but which is certainly an overloaded primitive
-- type!).
data Subst t = Subst [TypeParam] t | ExpSubst Exp
  deriving (Show)

instance (Pretty t) => Pretty (Subst t) where
  pretty (Subst [] t) = pretty t
  pretty (Subst tps t) = mconcat (map pretty tps) <> colon <+> pretty t
  pretty (ExpSubst e) = pretty e

instance Functor Subst where
  fmap f (Subst ps t) = Subst ps $ f t
  fmap _ (ExpSubst e) = ExpSubst e

-- | Create a type substitution corresponding to a type binding.
substFromAbbr :: TypeBinding -> Subst StructRetType
substFromAbbr (TypeAbbr _ ps rt) = Subst ps rt

-- | Substitutions to apply in a type.
type TypeSubs = VName -> Maybe (Subst StructRetType)

-- | Class of types which allow for substitution of types with no
-- annotations for type variable names.
class Substitutable a where
  applySubst :: TypeSubs -> a -> a

instance Substitutable (RetTypeBase Size Freshness) where
  applySubst f (RetType dims t) =
    let RetType more_dims t' = substTypesRet f' t
     in RetType (dims ++ more_dims) t'
    where
      f' = fmap (fmap (second (const mempty))) . f

instance Substitutable (RetTypeBase Size NoMode) where
  applySubst f (RetType dims t) =
    let RetType more_dims t' = substTypesRet f t
     in RetType (dims ++ more_dims) t'

instance Substitutable StructType where
  applySubst = substTypesAny

instance Substitutable ParamType where
  applySubst f = substTypesAny $ fmap (fmap $ second $ const Observe) . f

instance Substitutable (TypeBase Size Freshness) where
  applySubst f = substTypesAny $ fmap (fmap $ second $ const Nonfresh) . f

instance Substitutable Exp where
  applySubst f = runIdentity . mapOnExp
    where
      mapOnExp (Var (QualName _ v) _ _)
        | Just (ExpSubst e') <- f v = pure e'
      mapOnExp e' = astMap mapper e'

      mapper =
        ASTMapper
          { mapOnExp,
            mapOnName = pure,
            mapOnStructType = pure . applySubst f,
            mapOnParamType = pure . applySubst f,
            mapOnResRetType = pure . applySubst f
          }

instance (Substitutable d) => Substitutable (Shape d) where
  applySubst f = fmap $ applySubst f

instance Substitutable (Pat StructType) where
  applySubst f = runIdentity . astMap mapper
    where
      mapper =
        ASTMapper
          { mapOnExp = pure . applySubst f,
            mapOnName = pure,
            mapOnStructType = pure . applySubst f,
            mapOnParamType = pure . applySubst f,
            mapOnResRetType = pure . applySubst f
          }

instance Substitutable (Pat ParamType) where
  applySubst f = runIdentity . astMap mapper
    where
      mapper =
        ASTMapper
          { mapOnExp = pure . applySubst f,
            mapOnName = pure,
            mapOnStructType = pure . applySubst f,
            mapOnParamType = pure . applySubst f,
            mapOnResRetType = pure . applySubst f
          }

applyType ::
  (Monoid o) =>
  [TypeParam] ->
  TypeBase Size o ->
  [StructTypeArg] ->
  TypeBase Size o
applyType ps t args = substTypesAny (`M.lookup` substs) t
  where
    substs = M.fromList $ zipWith mkSubst ps args
    -- We are assuming everything has already been type-checked for correctness.
    mkSubst (TypeParamDim pv _) (TypeArgDim e) =
      (pv, ExpSubst e)
    mkSubst (TypeParamType _ pv _) (TypeArgType at) =
      (pv, Subst [] $ RetType [] $ second mempty at)
    mkSubst p a =
      error $ "applyType mkSubst: cannot substitute " ++ prettyString a ++ " for " ++ prettyString p

-- In case we are substituting the same RetType in multiple
-- places, we must ensure each instance is given distinct
-- dimensions.  E.g. substituting 'a ↦ ?[n].[n]bool' into '(a,a)'
-- should give '?[n][m].([n]bool,[m]bool)'.
--
-- XXX: the size names we invent here not globally unique.  This
-- is _probably_ not a problem, since substituting types with
-- outermost non-null existential sizes is done only when type
-- checking modules and monomorphising.
freshDims ::
  (Monoid o) =>
  RetTypeBase Size o ->
  State [VName] (RetTypeBase Size o)
freshDims (RetType [] t) = pure $ RetType [] t
freshDims (RetType ext t) = do
  seen_ext <- get
  if not $ any (`elem` seen_ext) ext
    then pure $ RetType ext t
    else do
      let start = maximum $ map baseTag seen_ext
          ext' = zipWith VName (map baseName ext) [start + 1 ..]
          mkSubst = ExpSubst . flip sizeFromName mempty . qualName
          extsubsts = M.fromList $ zip ext $ map mkSubst ext'
          RetType [] t' = substTypesRet (`M.lookup` extsubsts) t
      pure $ RetType ext' t'

substTypesRet ::
  (Monoid o) =>
  (VName -> Maybe (Subst (RetTypeBase Size o))) ->
  TypeBase Size o ->
  RetTypeBase Size o
substTypesRet lookupSubst ot =
  let (t', dims) = runState (onType ot) []
   in RetType dims (fromMaybe ot t')
  where
    -- 'onType' returns 'Nothing' when the substitution does not change
    -- the type, so that the (very common) unchanged parts are shared
    -- rather than reconstructed. 'fromMaybe' at each level splices in
    -- the original subterm for unchanged children.
    onType ::
      forall o.
      (Monoid o) =>
      TypeBase Size o ->
      State [VName] (Maybe (TypeBase Size o))

    onType (Array o shape et) = do
      et' <- onType (Scalar et)
      let shape' = onShape shape
      pure $ case (shape', et') of
        (Nothing, Nothing) -> Nothing
        _ ->
          Just $
            arrayOfWithAliases o (fromMaybe shape shape') (fromMaybe (Scalar et) et')
    onType (Scalar (Prim _)) = pure Nothing
    onType (Scalar (TypeVar o v targs)) = do
      targs' <- mapM subsTypeArg targs
      case lookupSubst $ qualLeaf v of
        Just (Subst ps rt) -> do
          RetType ext t <- freshDims rt
          modify (ext ++)
          let targs'' = zipWith fromMaybe targs targs'
          pure $ Just $ second (<> o) $ applyType ps (second (const o) t) targs''
        _ ->
          pure $
            if all isNothing targs'
              then Nothing
              else Just $ Scalar $ TypeVar o v (zipWith fromMaybe targs targs')
    onType (Scalar (Record ts)) = do
      ts' <- traverse onType ts
      pure $
        if all isNothing ts'
          then Nothing
          else Just $ Scalar $ Record $ M.intersectionWith fromMaybe ts ts'
    onType (Scalar (Arrow o v d t1 t2)) = do
      t1' <- onType t1
      t2' <- onRetType t2
      pure $ case (t1', t2') of
        (Nothing, Nothing) -> Nothing
        _ -> Just $ Scalar $ Arrow o v d (fromMaybe t1 t1') (fromMaybe t2 t2')
    onType (Scalar (Sum ts)) = do
      ts' <- traverse (traverse onType) ts
      pure $
        if all (all isNothing) ts'
          then Nothing
          else Just $ Scalar $ Sum $ M.intersectionWith (zipWith fromMaybe) ts ts'

    onRetType (RetType dims t) = do
      ext <- get
      case runState (onType t) ext of
        (Nothing, _) -> pure Nothing
        (Just t', ext') -> do
          let new_ext = ext' L.\\ ext
          case t of
            Scalar Arrow {} -> do
              put ext'
              pure $ Just $ RetType dims t'
            _ ->
              pure $ Just $ RetType (new_ext <> dims) t'

    -- Applied type arguments are rare; substitute conservatively (do
    -- not bother sharing them).
    subsTypeArg (TypeArgType t) = do
      let RetType dims t' = substTypesRet lookupSubst' t
      modify (dims ++)
      pure $ Just $ TypeArgType t'
    subsTypeArg (TypeArgDim v) =
      pure $ TypeArgDim <$> onSize v

    onShape (Shape ds) =
      let ds' = map onSize ds
       in if all isNothing ds'
            then Nothing
            else Just $ Shape $ zipWith fromMaybe ds ds'

    -- A bare size variable is either substituted or unchanged (its own
    -- type is always i64). Anything more complex is substituted
    -- conservatively (rare in types).
    onSize (Var (QualName _ v) _ _)
      | Just (ExpSubst e') <- lookupSubst' v = Just e'
    onSize (Var {}) = Nothing
    onSize e = Just $ applySubst lookupSubst' e

    lookupSubst' = fmap (fmap $ second (const NoMode)) . lookupSubst

-- | Perform substitutions, from type names to types, on a type. Works
-- regardless of what shape and freshness information is attached to the type.
substTypesAny ::
  (Monoid o) =>
  (VName -> Maybe (Subst (RetTypeBase Size o))) ->
  TypeBase Size o ->
  TypeBase Size o
substTypesAny lookupSubst ot =
  case substTypesRet lookupSubst ot of
    RetType [] ot' -> ot'
    RetType dims ot' ->
      -- XXX HACK FIXME: turn any sizes that propagate to the top into
      -- AnySize.  This should _never_ happen during type-checking, but
      -- may happen as we substitute types during monomorphisation and
      -- defunctorisation later on. See Note [AnySize]
      let toAny (Var v _ _)
            | qualLeaf v `elem` dims =
                anySize (baseTag (qualLeaf v))
          toAny d = d
       in first toAny ot'

-- | Substitution without caring about sizes.
substTyVars :: (Monoid o) => (VName -> Maybe (TypeBase d NoMode)) -> TypeBase d o -> TypeBase d o
substTyVars f (Scalar (TypeVar o qn args)) =
  case f $ qualLeaf qn of
    Just t' -> second (const mempty) $ substTyVars f t'
    Nothing -> Scalar (TypeVar o qn (map onArg args))
      where
        onArg (TypeArgType t) = TypeArgType $ substTyVars f t
        onArg (TypeArgDim e) = TypeArgDim e
substTyVars _ (Scalar (Prim pt)) = Scalar $ Prim pt
substTyVars f (Scalar (Record fs)) = Scalar $ Record $ M.map (substTyVars f) fs
substTyVars f (Scalar (Sum cs)) = Scalar $ Sum $ M.map (map $ substTyVars f) cs
substTyVars f (Scalar (Arrow o pname d t1 (RetType ext t2))) =
  Scalar $
    Arrow o pname d (substTyVars f t1) $
      RetType ext $
        substTyVars f t2 `setMode` freshness t2
substTyVars f (Array o shape elemt) =
  arrayOfWithAliases o shape $ substTyVars f $ Scalar elemt

-- Note [AnySize]
--
-- Consider a program:
--
-- module m : { type~ t } = { type~ t = ?[n].[n]bool }
-- let f (x: m.t) (y: m.t) = 0
--
-- After defunctorisation (and inlining the definitions of types), we
-- want this:
--
-- let f [n][m] (x: [n]bool) (y: [m]bool) = 0
--
-- But this means that defunctorisation would need to redo some amount
-- of size inference.  Not so complicated in the example above, but
-- what if loops and branches are involved?
--
-- So instead, what defunctorisation actually does is produce this:
--
-- let f (x: []bool) (y: []bool) = 0
--
-- I.e. we put in empty dimensions (AnySize), which are much later
-- turned into distinct sizes in Futhark.Internalise.Exps.  This will
-- result in unnecessary dynamic size checks, which will hopefully be
-- optimised away.
--
-- Important: The type checker will _never_ produce programs with
-- AnySize, but unfortunately some of the compilation steps
-- (defunctorisation, monomorphisation, defunctionalisation) will do
-- so.  Similarly, the core language is also perfectly well behaved.
--
-- Example with monomorphisation:
--
-- let f '~a (b: bool) (x: () -> a) (y: () -> a) : a = if b then x () else y ()
-- let g = f true (\() -> [1]) (\() -> [1,2])
--
-- This should produce:
--
-- let f (b: bool) (x: () -> ?[n].[n]i32) (y: () -> ?[m].[m]i32) : ?[k].[k]i32 =
--   if b then x () else y ()
--
-- Not so easy!  Again, what we actually produce is
--
-- let f (b: bool) (x: () -> []i32) (y: () -> []i32) : []i32 =
--   if b then x () else y ()
