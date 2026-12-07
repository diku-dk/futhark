-- | Implementation of the Futhark module system (at least most of it;
-- some is scattered elsewhere in the type checker).
module Language.Futhark.TypeChecker.Modules
  ( matchMTys,
    newNamesForMTy,
    hiddenSizeRefs,
    refineEnv,
    applyFunctor,
  )
where

import Control.Monad
import Control.Monad.Identity
import Data.Either
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Ord
import Data.Set qualified as S
import Futhark.Util.Pretty
import Language.Futhark
import Language.Futhark.Semantic
import Language.Futhark.Traversals
import Language.Futhark.TypeChecker.Monad
import Language.Futhark.TypeChecker.Types
import Language.Futhark.TypeChecker.Unify (doUnification)
import Prelude hiding (abs, mod)

-- The substitution functions below fail if the substitution would produce an
-- existential size in a value's type outside of function parameters (#2120).
-- Such a size is turned into a size parameter of the value (which is correct
-- only for sizes in function parameters), and so would let the value be used at
-- any size.

substituteTypesInMod :: Loc -> TypeSubs -> Mod -> Either TypeError Mod
substituteTypesInMod loc substs (ModEnv e) =
  ModEnv <$> substituteTypesInEnv loc substs e
substituteTypesInMod loc substs (ModFun (FunModType abs mod mty)) =
  fmap ModFun $
    FunModType abs
      <$> substituteTypesInMod loc substs mod
      <*> substituteTypesInMTy loc substs mty

substituteTypesInMTy :: Loc -> TypeSubs -> MTy -> Either TypeError MTy
substituteTypesInMTy loc substs (MTy abs mod) =
  MTy abs <$> substituteTypesInMod loc substs mod

substituteTypesInEnv :: Loc -> TypeSubs -> Env -> Either TypeError Env
substituteTypesInEnv loc substs env = do
  vtable <- M.traverseWithKey (substituteTypesInBoundV loc substs) $ envVtable env
  modtable <- traverse (substituteTypesInMod loc substs) $ envModTable env
  pure $
    env
      { envVtable = vtable,
        envTypeTable = M.mapWithKey subT $ envTypeTable env,
        envModTable = modtable
      }
  where
    subT name (TypeAbbr l _ _)
      | Just (Subst ps rt) <- substs name = TypeAbbr l ps rt
    subT _ (TypeAbbr l ps (RetType dims t)) =
      TypeAbbr l ps $ applySubst substs $ RetType dims t

substituteTypesInBoundV :: Loc -> TypeSubs -> VName -> BoundV -> Either TypeError BoundV
substituteTypesInBoundV loc substs v (BoundV tps t) = do
  let RetType dims t' = applySubst substs $ RetType [] t
      (witnessed, _) = determineSizeWitnesses t'
  when (any (`S.member` witnessed) dims) $ topLevelSize loc v
  pure $ BoundV (tps <> map (`TypeParamDim` mempty) dims) t'

-- | All names defined in the 'Env', not counting those defined inside the
-- types of parametric modules.
allNamesInEnv :: Env -> S.Set VName
allNamesInEnv (Env vtable ttable stable modtable _names) =
  S.unions
    [ M.keysSet vtable,
      M.keysSet ttable,
      M.keysSet stable,
      M.keysSet modtable,
      foldMap allNamesInVal vtable,
      foldMap allNamesInType ttable,
      foldMap allNamesInMTy stable,
      foldMap allNamesInMod modtable
    ]
  where
    allNamesInType (TypeAbbr _ ps _) = S.fromList $ map typeParamName ps
    allNamesInVal (BoundV ps _) = S.fromList $ map typeParamName ps

-- | As 'allNamesInEnv', but for 'Mod's.
allNamesInMod :: Mod -> S.Set VName
allNamesInMod (ModEnv env) = allNamesInEnv env
allNamesInMod ModFun {} = mempty

-- | As 'allNamesInEnv', but for 'MTy's.
allNamesInMTy :: MTy -> S.Set VName
allNamesInMTy (MTy abs mod) =
  S.fromList (map qualLeaf $ M.keys abs) <> allNamesInMod mod

-- | Each binding in the module, described by its specification, with the names
-- its type uses in sizes, other than those it binds itself.
sizeRefsInMod :: Mod -> [(Doc (), S.Set VName)]
sizeRefsInMod (ModEnv env) = sizeRefsInEnv env
sizeRefsInMod (ModFun (FunModType _ p_mod (MTy _ body_mod))) =
  map (fmap (`S.difference` bound)) $ sizeRefsInMod p_mod <> sizeRefsInMod body_mod
  where
    bound = allNamesInMod p_mod <> allNamesInMod body_mod

sizeRefsInEnv :: Env -> [(Doc (), S.Set VName)]
sizeRefsInEnv env =
  map valRefs (M.toList (envVtable env))
    <> map typeRefs (M.toList (envTypeTable env))
    <> concatMap sizeRefsInMod (M.elems (envModTable env))
    <> concatMap mtyRefs (M.elems (envModTypeTable env))
  where
    valRefs (v, BoundV tps t) =
      ( hsep ("val" : prettyName v : map pretty tps) <+> colon <+> align (pretty t),
        fvVars (freeInType t) `S.difference` S.fromList (map typeParamName tps)
      )
    typeRefs (v, TypeAbbr l ps (RetType ext t)) =
      ( hsep (("type" <> pretty l) : prettyName v : map pretty ps) <+> equals <+> align (pretty t),
        fvVars (freeInType t)
          `S.difference` S.fromList (map typeParamName ps <> ext)
      )
    mtyRefs (MTy _ mod) =
      map (fmap (`S.difference` allNamesInMod mod)) $ sizeRefsInMod mod

-- | The sizes in the types of a module that refer to names that cannot be
-- referred to through the given environment or the module itself, each with the
-- specification of a binding whose type refers to it. If this list is nonempty,
-- then it implies a corresponding module type cannot be expressed (and so this
-- module should be rejected).
hiddenSizeRefs :: Env -> Mod -> [(Doc (), VName)]
hiddenSizeRefs outer mod =
  [ (spec, x)
  | (spec, refs) <- sizeRefsInMod mod,
    x <- S.toList $ refs `S.difference` visible,
    baseTag x > maxIntrinsicTag
  ]
  where
    visible = allNamesInEnv outer <> allNamesInMod mod

-- | Create unique renames for the module type. This is used for e.g. generative
-- functor application. The returned substitution maps new names to old names.
-- Names defined inside the type of a parametric module are not renamed.
newNamesForMTy :: MTy -> TypeM (MTy, M.Map VName VName)
newNamesForMTy orig_mty = do
  pairs <- forM (S.toList $ allNamesInMTy orig_mty) $ \v -> do
    v' <- newName v
    pure (v, v')
  let substs = M.fromList pairs
      new_mty = substituteInMTy substs orig_mty
  addTySet $ mtyAbs new_mty
  pure (new_mty, M.fromList [(v', v) | (v, v') <- pairs])
  where
    substituteInMTy :: M.Map VName VName -> MTy -> MTy
    substituteInMTy substs (MTy mty_abs mty_mod) =
      MTy (M.mapKeys (fmap substitute) mty_abs) (substituteInMod mty_mod)
      where
        substituteInEnv (Env vtable ttable _stable modtable names) =
          let vtable' = substituteInMap substituteInBinding vtable
              ttable' = substituteInMap substituteInTypeBinding ttable
              mtable' = substituteInMap substituteInMod modtable
           in Env
                { envVtable = vtable',
                  envTypeTable = ttable',
                  envModTypeTable = mempty,
                  envModTable = mtable',
                  envNameMap = M.map (fmap substitute) names
                }

        substitute v =
          fromMaybe v $ M.lookup v substs

        substituteInExp :: Exp -> Exp
        substituteInExp = runIdentity . astMap mapper
          where
            mapper =
              ASTMapper
                { mapOnExp = pure . substituteInExp,
                  mapOnName = pure . substituteInQualName,
                  mapOnStructType = pure . substituteInType,
                  mapOnParamType = pure . substituteInType,
                  mapOnResRetType = pure . substituteInRetType
                }

        substituteInQualName (QualName qs v) =
          QualName (map substitute qs) (substitute v)

        substituteInMap f m =
          let (ks, vs) = unzip $ M.toList m
           in M.fromList $
                zip
                  (map (\k -> fromMaybe k $ M.lookup k substs) ks)
                  (map f vs)

        substituteInBinding (BoundV ps t) =
          BoundV (map substituteInTypeParam ps) (substituteInType t)

        substituteInMod (ModEnv env) =
          ModEnv $ substituteInEnv env
        substituteInMod (ModFun funsig) =
          ModFun $ substituteInFunModType funsig

        substituteInFunModType (FunModType abs mod mty) =
          FunModType
            (M.mapKeys (fmap substitute) abs)
            (substituteInMod mod)
            (substituteInMTy substs mty)

        substituteInTypeBinding (TypeAbbr l ps t) =
          TypeAbbr l (map substituteInTypeParam ps) $ substituteInRetType t

        substituteInTypeParam (TypeParamDim p loc) =
          TypeParamDim (substitute p) loc
        substituteInTypeParam (TypeParamType l p loc) =
          TypeParamType l (substitute p) loc

        substituteInScalarType :: ScalarTypeBase Size o -> ScalarTypeBase Size o
        substituteInScalarType (TypeVar o v targs) =
          TypeVar o (substituteInQualName v) $ map substituteInTypeArg targs
        substituteInScalarType (Prim t) =
          Prim t
        substituteInScalarType (Record ts) =
          Record $ fmap substituteInType ts
        substituteInScalarType (Sum ts) =
          Sum $ (fmap . fmap) substituteInType ts
        substituteInScalarType (Arrow als v d1 t1 (RetType dims t2)) =
          Arrow als v d1 (substituteInType t1) $ RetType dims $ substituteInType t2

        substituteInRetType :: RetTypeBase Size o -> RetTypeBase Size o
        substituteInRetType (RetType ext t) =
          RetType (map substitute ext) $ substituteInType t

        substituteInType :: TypeBase Size o -> TypeBase Size o
        substituteInType (Scalar t) = Scalar $ substituteInScalarType t
        substituteInType (Array o shape t) =
          Array o (substituteInShape shape) $ substituteInScalarType t

        substituteInShape (Shape ds) = Shape $ map substituteInExp ds

        substituteInTypeArg (TypeArgDim e) =
          TypeArgDim $ substituteInExp e
        substituteInTypeArg (TypeArgType t) =
          TypeArgType $ substituteInType t

mtyTypeAbbrs :: MTy -> M.Map VName TypeBinding
mtyTypeAbbrs (MTy _ mod) = modTypeAbbrs mod

modTypeAbbrs :: Mod -> M.Map VName TypeBinding
modTypeAbbrs (ModEnv env) =
  envTypeAbbrs env
modTypeAbbrs (ModFun (FunModType _ mod mty)) =
  modTypeAbbrs mod <> mtyTypeAbbrs mty

envTypeAbbrs :: Env -> M.Map VName TypeBinding
envTypeAbbrs env =
  envTypeTable env
    <> (mconcat . map modTypeAbbrs . M.elems . envModTable) env

-- | Refine the given type name in the given env, with a type of the given
-- liftedness.
refineEnv ::
  SrcLoc ->
  TySet ->
  Env ->
  QualName Name ->
  [TypeParam] ->
  Liftedness ->
  StructRetType ->
  TypeM (QualName VName, TySet, Env)
refineEnv loc tset env tname ps t_l t
  | Just (tname', TypeAbbr _ cur_ps (RetType _ (Scalar (TypeVar _ (QualName qs v) _)))) <-
      findTypeDef tname (ModEnv env),
    Just abs_l <- M.lookup (QualName (qualQuals tname') v) tset =
      if paramsMatch cur_ps ps
        then do
          let t_l' = if null (retDims t) then t_l else max SizeLifted t_l
          when (t_l' > abs_l) $
            typeError loc mempty . withIndexLink "refine-liftedness" $
              "Cannot refine"
                <+> liftednessMsg abs_l
                <+> dquotes (pretty tname)
                <+> "with"
                <+> liftednessMsg t_l'
                <+> dquotes (pretty t)
                <> "."
          let substs =
                flip M.lookup $
                  M.fromList
                    [ (qualLeaf tname', Subst cur_ps t),
                      (v, Subst ps t)
                    ]
          env' <- badOnLeft $ substituteTypesInEnv (locOf loc) substs env
          pure (tname', QualName qs v `M.delete` tset, env')
        else
          typeError loc mempty $
            "Cannot refine a type having"
              <+> tpMsg ps
              <> " with a type having "
              <> tpMsg cur_ps
              <> "."
  | otherwise =
      typeError loc mempty $ dquotes (pretty tname) <+> "is not an abstract type in the module type."
  where
    liftednessMsg Unlifted = "a non-lifted type"
    liftednessMsg SizeLifted = "a size-lifted type"
    liftednessMsg Lifted = "a lifted type"
    tpMsg [] = "no type parameters"
    tpMsg xs = "type parameters" <+> hsep (map pretty xs)

paramsMatch :: [TypeParam] -> [TypeParam] -> Bool
paramsMatch ps1 ps2 = length ps1 == length ps2 && all match (zip ps1 ps2)
  where
    match (TypeParamType l1 _ _, TypeParamType l2 _ _) = l1 <= l2
    match (TypeParamDim _ _, TypeParamDim _ _) = True
    match _ = False

findBinding ::
  (Env -> M.Map VName v) ->
  Namespace ->
  Name ->
  Env ->
  Maybe (VName, v)
findBinding table namespace name the_env = do
  QualName _ name' <- M.lookup (namespace, name) $ envNameMap the_env
  (name',) <$> M.lookup name' (table the_env)

findTypeDef :: QualName Name -> Mod -> Maybe (QualName VName, TypeBinding)
findTypeDef _ ModFun {} = Nothing
findTypeDef (QualName [] name) (ModEnv the_env) = do
  (name', tb) <- findBinding envTypeTable Type name the_env
  pure (qualName name', tb)
findTypeDef (QualName (q : qs) name) (ModEnv the_env) = do
  (q', q_mod) <- findBinding envModTable Term q the_env
  (QualName qs' name', tb) <- findTypeDef (QualName qs name) q_mod
  pure (QualName (q' : qs') name', tb)

resolveAbsTypes ::
  TySet ->
  Mod ->
  TySet ->
  Loc ->
  Either TypeError (M.Map VName (QualName VName, TypeBinding))
resolveAbsTypes mod_abs mod sig_abs loc =
  fmap M.fromList . forM (M.toList sig_abs) $ \(name, name_l) ->
    case findTypeDef (fmap baseName name) mod of
      Just (name', TypeAbbr mod_l ps t)
        | mod_l > name_l ->
            mismatchedLiftedness
              name_l
              (map qualLeaf $ M.keys mod_abs)
              name
              (mod_l, ps, t)
        | name_l < SizeLifted,
          not $ null $ retDims t ->
            anonymousSizes
              (map qualLeaf $ M.keys mod_abs)
              name
              (mod_l, ps, t)
        | otherwise ->
            pure (qualLeaf name, (name', TypeAbbr name_l ps t))
      _ ->
        missingType loc $ fmap baseName name
  where
    mismatchedLiftedness name_l abs name mod_t =
      Left . TypeError (locOf loc) mempty $
        "Module defines"
          </> indent 2 (ppTypeAbbr abs name mod_t)
          </> "but module type requires"
          <+> what
          <> "."
      where
        what = case name_l of
          Unlifted -> "a non-lifted type"
          SizeLifted -> "a size-lifted type"
          Lifted -> "a lifted type"

    anonymousSizes abs name mod_t =
      Left . TypeError (locOf loc) mempty $
        "Module defines"
          </> indent 2 (ppTypeAbbr abs name mod_t)
          </> "which contains anonymous sizes, but module type requires non-lifted type."

resolveMTyNames ::
  MTy ->
  MTy ->
  M.Map VName (QualName VName)
resolveMTyNames = resolveMTyNames'
  where
    resolveMTyNames' (MTy _mod_abs mod) (MTy _sig_abs sig) =
      resolveModNames mod sig

    resolveModNames (ModEnv mod_env) (ModEnv sig_env) =
      resolveEnvNames mod_env sig_env
    resolveModNames (ModFun mod_fun) (ModFun sig_fun) =
      resolveModNames (funModTypeMod mod_fun) (funModTypeMod sig_fun)
        <> resolveMTyNames' (funModTypeMty mod_fun) (funModTypeMty sig_fun)
    resolveModNames _ _ =
      mempty

    resolveEnvNames mod_env sig_env =
      let mod_substs = resolve Term mod_env $ envModTable sig_env
          onMod (modname, mod_env_mod) =
            case M.lookup modname mod_substs of
              Just (QualName _ modname')
                | Just sig_env_mod <-
                    M.lookup modname' $ envModTable mod_env ->
                    resolveModNames sig_env_mod mod_env_mod
              _ -> mempty
       in mconcat
            [ resolve Term mod_env $ envVtable sig_env,
              resolve Type mod_env $ envVtable sig_env,
              resolve Signature mod_env $ envVtable sig_env,
              mod_substs,
              mconcat $ map onMod $ M.toList $ envModTable sig_env
            ]

    resolve namespace mod_env = M.mapMaybeWithKey resolve'
      where
        resolve' name _ =
          M.lookup (namespace, baseName name) $ envNameMap mod_env

missingType :: (Pretty a) => Loc -> a -> Either TypeError b
missingType loc name =
  Left . TypeError loc mempty $
    "Module does not define a type named" <+> dquotes (pretty name) <> "."

missingVal :: (Pretty a) => Loc -> a -> Either TypeError b
missingVal loc name =
  Left . TypeError loc mempty $
    "Module does not define a value named" <+> dquotes (pretty name) <> "."

topLevelSize :: Loc -> VName -> Either TypeError b
topLevelSize loc name =
  Left . TypeError loc mempty $
    "Type substitution in" <+> dquotes (prettyName name) <+> "results in a top-level size."

missingMod :: (Pretty a) => Loc -> a -> Either TypeError b
missingMod loc name =
  Left . TypeError loc mempty $
    "Module does not define a module named" <+> dquotes (pretty name) <> "."

mismatchedType ::
  Loc ->
  [VName] ->
  [VName] ->
  VName ->
  (Liftedness, [TypeParam], StructRetType) ->
  (Liftedness, [TypeParam], StructRetType) ->
  Either TypeError b
mismatchedType loc abs quals name spec_t env_t =
  Left . TypeError loc mempty $
    "Module defines"
      </> indent 2 (ppTypeAbbr abs (QualName quals name) env_t)
      </> "but module type requires"
      </> indent 2 (ppTypeAbbr abs (QualName quals name) spec_t)

ppTypeAbbr :: [VName] -> QualName VName -> (Liftedness, [TypeParam], StructRetType) -> Doc a
ppTypeAbbr abs name (l, ps, RetType [] (Scalar (TypeVar _ tn args)))
  | qualLeaf tn `elem` abs,
    map typeParamToArg ps == args =
      "type"
        <> pretty l
          <+> pretty name
          <+> hsep (map pretty ps)
ppTypeAbbr _ name (l, ps, t) =
  "type"
    <> pretty l
      <+> hsep (pretty name : map pretty ps)
      <+> equals
      <+> nest 2 (align (pretty t))

-- | Return new renamed/abstracted env, as well as a mapping from
-- names in the signature to names in the new env.  This is used for
-- functor application.  The first env is the module env, and the
-- second the env it must match.
matchMTys ::
  MTy ->
  MTy ->
  Loc ->
  Either TypeError (M.Map VName VName)
matchMTys orig_mty orig_mty_sig =
  matchMTys'
    (M.map (ExpSubst . flip sizeFromName mempty) $ resolveMTyNames orig_mty orig_mty_sig)
    []
    orig_mty
    orig_mty_sig
  where
    matchMTys' ::
      M.Map VName (Subst StructRetType) ->
      [VName] ->
      MTy ->
      MTy ->
      Loc ->
      Either TypeError (M.Map VName VName)

    matchMTys' _ _ (MTy _ ModFun {}) (MTy _ ModEnv {}) loc =
      Left $
        TypeError
          loc
          mempty
          "Cannot match parametric module with non-parametric module type."
    matchMTys' _ _ (MTy _ ModEnv {}) (MTy _ ModFun {}) loc =
      Left $
        TypeError
          loc
          mempty
          "Cannot match non-parametric module with paramatric module type."
    matchMTys' old_abs_subst_to_type quals (MTy mod_abs mod) (MTy sig_abs sig) loc = do
      -- Check that abstract types in 'sig' have an implementation in
      -- 'mod'.  This also gives us a substitution that we use to check
      -- the types of values.
      abs_substs <- resolveAbsTypes mod_abs mod sig_abs loc

      let abs_subst_to_type =
            old_abs_subst_to_type <> M.map (substFromAbbr . snd) abs_substs
          abs_name_substs = M.map (qualLeaf . fst) abs_substs
      substs <- matchMods abs_subst_to_type quals mod sig loc
      pure (substs <> abs_name_substs)

    matchMods ::
      M.Map VName (Subst StructRetType) ->
      [VName] ->
      Mod ->
      Mod ->
      Loc ->
      Either TypeError (M.Map VName VName)
    matchMods _ _ ModEnv {} ModFun {} loc =
      Left $
        TypeError
          loc
          mempty
          "Cannot match non-parametric module with parametric module type."
    matchMods _ _ ModFun {} ModEnv {} loc =
      Left $
        TypeError
          loc
          mempty
          "Cannot match parametric module with non-parametric module type."
    matchMods abs_subst_to_type quals (ModEnv mod) (ModEnv sig) loc =
      matchEnvs abs_subst_to_type quals mod sig loc
    matchMods
      abs_subst_to_type
      quals
      (ModFun (FunModType mod_abs mod_pmod mod_mod))
      (ModFun (FunModType sig_abs sig_pmod sig_mod))
      loc = do
        -- The parameter is matched contravariantly, meaning the signature
        -- parameter must match the concrete one. This solves the abstract types
        -- of the concrete parameter in terms of the signature parameter (the
        -- latter being rigid), giving a realisation that we then apply to the
        -- concrete body, so the body can be matched covariantly with everything
        -- expressed in the names of the signature parameter. The
        -- 'abs_subst_to_type' substitution maps abstract types of enclosing
        -- module types to their concrete definitions, and is applied to the
        -- signature parameter so that it uses the same type names as the
        -- concrete parameter.
        sig_pmod' <-
          substituteTypesInMod loc (`M.lookup` abs_subst_to_type) sig_pmod
        p_real <-
          M.map (substFromAbbr . snd)
            <$> resolveAbsTypes sig_abs sig_pmod' mod_abs loc
        pmod_substs <- matchMods p_real quals sig_pmod' mod_pmod loc
        mod_mod' <- substituteTypesInMTy loc (`M.lookup` p_real) mod_mod
        mod_substs <- matchMTys' abs_subst_to_type quals mod_mod' sig_mod loc
        -- Name mapping from the signature parameter to the concrete one.
        abs_name_substs <-
          M.map (qualLeaf . fst) <$> resolveAbsTypes mod_abs mod_pmod sig_abs loc
        pure $
          -- Avoid including substitutions that refer to abstract types, as this
          -- results in circular substitutions (#2407).
          M.filterWithKey (\k _ -> qualName k `M.notMember` mod_abs) pmod_substs
            <> mod_substs
            <> abs_name_substs

    matchEnvs ::
      M.Map VName (Subst StructRetType) ->
      [VName] ->
      Env ->
      Env ->
      Loc ->
      Either TypeError (M.Map VName VName)
    matchEnvs abs_subst_to_type quals env sig loc = do
      -- XXX: we only want to create substitutions for visible names.
      -- This must be wrong in some cases.  Probably we need to
      -- rethink how we do shadowing for module types.
      let visible = S.fromList $ map qualLeaf $ M.elems $ envNameMap sig
          isVisible name = name `S.member` visible

      -- Check that all type abbreviations are correctly defined.
      abbr_name_substs <- fmap M.fromList $
        forM (filter (isVisible . fst) $ M.toList $ envTypeTable sig) $
          \(name, TypeAbbr spec_l spec_ps spec_t) ->
            case findBinding envTypeTable Type (baseName name) env of
              Just (name', TypeAbbr l ps t) ->
                matchTypeAbbr loc abs_subst_to_type quals name spec_l spec_ps spec_t name' l ps t
              Nothing -> missingType loc $ baseName name

      -- Check that all values are defined correctly, substituting the
      -- abstract types first.
      val_substs <- fmap M.fromList $
        forM (M.toList $ envVtable sig) $ \(name, spec_bv) -> do
          spec_bv' <-
            substituteTypesInBoundV loc (`M.lookup` abs_subst_to_type) name spec_bv
          case findBinding envVtable Term (baseName name) env of
            Just (name', bv) -> matchVal loc quals name spec_bv' name' bv
            _ -> missingVal loc (baseName name)

      -- Check for correct modules.
      mod_substs <- fmap M.unions $
        forM (M.toList $ envModTable sig) $ \(name, modspec) ->
          case findBinding envModTable Term (baseName name) env of
            Just (name', mod) ->
              M.insert name name'
                <$> matchMods abs_subst_to_type (quals ++ [name]) mod modspec loc
            Nothing ->
              missingMod loc $ baseName name

      pure $ val_substs <> mod_substs <> abbr_name_substs

    matchTypeAbbr ::
      Loc ->
      M.Map VName (Subst StructRetType) ->
      [VName] ->
      VName ->
      Liftedness ->
      [TypeParam] ->
      StructRetType ->
      VName ->
      Liftedness ->
      [TypeParam] ->
      StructRetType ->
      Either TypeError (VName, VName)
    matchTypeAbbr loc abs_subst_to_type quals spec_name spec_l spec_ps spec_t name l ps t = do
      -- Number of type parameters must match.
      unless (length spec_ps == length ps) $ nomatch spec_t

      -- Abstract types have a particular restriction to ensure that
      -- if we have a value of an abstract type 't [n]', then there is
      -- an array of size 'n' somewhere inside.
      when (M.member spec_name abs_subst_to_type) $
        case filter
          (`S.notMember` fst (determineSizeWitnesses (retType t)))
          (map typeParamName $ filter isSizeParam ps) of
          [] -> pure ()
          d : _ ->
            Left . TypeError loc mempty $
              "Type"
                </> indent 2 (ppTypeAbbr [] (QualName quals name) (l, ps, t))
                </> textwrap "cannot be made abstract because size parameter"
                </> indent 2 (prettyName d)
                </> textwrap "is not used constructively as an array size in the definition."

      let spec_t' = applySubst (`M.lookup` abs_subst_to_type) spec_t
          nonrigid = ps <> map (`TypeParamDim` mempty) (retDims t)
      case doUnification loc spec_ps nonrigid (retType spec_t') (retType t) of
        Right _ -> pure (spec_name, name)
        _ -> nomatch spec_t'
      where
        nomatch spec_t' =
          mismatchedType
            loc
            (M.keys abs_subst_to_type)
            quals
            spec_name
            (spec_l, spec_ps, spec_t')
            (l, ps, t)

    matchVal ::
      Loc ->
      [VName] ->
      VName ->
      BoundV ->
      VName ->
      BoundV ->
      Either TypeError (VName, VName)
    matchVal loc quals spec_name spec_v name v =
      case matchValBinding loc spec_v v of
        Nothing -> pure (spec_name, name)
        Just problem ->
          Left $
            TypeError loc mempty $
              "Module type specifies"
                </> indent 2 (ppValBind (QualName quals spec_name) spec_v)
                </> "but module provides"
                </> indent 2 (ppValBind (QualName quals spec_name) v)
                </> problem

    matchValBinding :: Loc -> BoundV -> BoundV -> Maybe (Doc ())
    matchValBinding loc (BoundV spec_tps orig_spec_t) (BoundV tps orig_t) = do
      case doUnification loc spec_tps tps (toStruct orig_spec_t) (toStruct orig_t) of
        Left (TypeError _ notes msg) ->
          Just $ msg <> pretty notes
        Right _ ->
          Nothing

    ppValBind v (BoundV tps t) =
      "val"
        <+> pretty v
        <+> hsep (map pretty tps)
        <+> colon
        </> indent 2 (align (pretty t))

-- | Apply a parametric module to an argument.
applyFunctor ::
  Loc ->
  FunModType ->
  MTy ->
  TypeM
    ( MTy,
      M.Map VName VName,
      M.Map VName VName
    )
applyFunctor applyloc (FunModType p_abs p_mod body_mty) a_mty = do
  p_subst <- badOnLeft $ matchMTys a_mty (MTy p_abs p_mod) applyloc

  -- Apply type abbreviations from a_mty to body_mty.
  let a_abbrs = mtyTypeAbbrs a_mty
      isSub v = case M.lookup v a_abbrs of
        Just abbr -> Just $ substFromAbbr abbr
        _ -> Just $ ExpSubst $ sizeFromName (qualName v) mempty
      type_subst = M.mapMaybe isSub p_subst
  body_mty' <- badOnLeft $ substituteTypesInMTy applyloc (`M.lookup` type_subst) body_mty
  (body_mty'', body_subst) <- newNamesForMTy body_mty'
  pure (body_mty'', p_subst, body_subst)
