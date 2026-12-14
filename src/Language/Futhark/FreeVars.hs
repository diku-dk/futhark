-- | Facilities for computing free term variables in various syntactic
-- constructs.
module Language.Futhark.FreeVars
  ( freeInExp,
    freeInExpAndTypes,
    freeInPat,
    freeInType,
    freeWithout,
    FV,
    fvVars,
  )
where

import Data.Set qualified as S
import Language.Futhark.Prop
import Language.Futhark.Syntax

-- | A set of names.
newtype FV = FV {unFV :: S.Set VName}
  deriving (Show)

-- | The set of names in an t'FV'.
fvVars :: FV -> S.Set VName
fvVars = unFV

instance Semigroup FV where
  FV x <> FV y = FV $ x <> y

instance Monoid FV where
  mempty = FV mempty

-- | Set subtraction.  Do not consider those variables as free.
freeWithout :: FV -> S.Set VName -> FV
freeWithout (FV x) y = FV $ x `S.difference` y

-- | As 'freeWithout', but for lists.
freeWithoutL :: FV -> [VName] -> FV
freeWithoutL fv y = fv `freeWithout` S.fromList y

ident :: Ident t -> FV
ident = FV . S.singleton . identName

-- | Compute the set of free variables of an expression.
freeInExp :: ExpBase Info VName -> FV
freeInExp = freeInExpWith $ const mempty

-- | Compute the set of free variables of an expression, including the sizes in
-- the types of all its subexpressions.
freeInExpAndTypes :: ExpBase Info VName -> FV
freeInExpAndTypes = freeInExpWith onExp
  where
    -- The type of a let-expression is that of its body, which is visited in the
    -- scope of the binders.
    onExp (AppExp LetPat {} _) = mempty
    onExp (AppExp _ (Info (AppRes t ext))) = freeInType t `freeWithoutL` ext
    onExp e = freeInType $ typeOf e

-- | The free variables of an expression, where each subexpression also
-- contributes what the given function finds in it.
freeInExpWith :: (ExpBase Info VName -> FV) -> ExpBase Info VName -> FV
freeInExpWith onExp = go
  where
    go expr =
      onExp expr <> case expr of
        Literal {} -> mempty
        IntLit {} -> mempty
        FloatLit {} -> mempty
        StringLit {} -> mempty
        Hole {} -> mempty
        Parens e _ -> go e
        QualParens _ e _ -> go e
        TupLit es _ -> foldMap go es
        RecordLit fs _ -> foldMap goField fs
          where
            goField (RecordFieldExplicit _ e _) = go e
            goField (RecordFieldImplicit (L _ vn) t _) = ident $ Ident vn t mempty
        ArrayVal {} -> mempty
        ArrayLit es t _ ->
          foldMap go es <> freeInType (unInfo t)
        AppExp (Range e me incl _) _ ->
          go e <> foldMap go me <> foldMap go incl
        Var qn _ _ -> FV $ S.singleton $ qualLeaf qn
        Ascript e _ _ -> go e
        Coerce e _ (Info t) _ ->
          go e <> freeInType t
        AppExp (LetPat let_sizes pat e1 e2 _) _ ->
          go e1
            <> ( (freeInPat pat <> go e2)
                   `freeWithoutL` (patNames pat <> map sizeName let_sizes)
               )
        AppExp (LetFun (vn, _) (tparams, pats, _, _, e1) e2 _) _ ->
          ( (go e1 <> foldMap freeInPat pats)
              `freeWithoutL` (foldMap patNames pats <> map typeParamName tparams)
          )
            <> (go e2 `freeWithout` S.singleton vn)
        AppExp (If e1 e2 e3 _) _ -> go e1 <> go e2 <> go e3
        AppExp (Apply f args _) _ -> go f <> foldMap (go . snd) args
        Negate e _ -> go e
        Not e _ -> go e
        Lambda pats e0 _ (Info (RetType dims t)) _ ->
          (foldMap freeInPat pats <> go e0 <> freeInType t)
            `freeWithoutL` (foldMap patNames pats <> dims)
        OpSection qn _ _ -> FV $ S.singleton $ qualLeaf qn
        OpSectionLeft qn _ e _ _ _ -> FV (S.singleton (qualLeaf qn)) <> go e
        OpSectionRight qn _ e _ _ _ -> FV (S.singleton (qualLeaf qn)) <> go e
        UpdateSection steps _ _ -> foldMap updateStep steps
        AppExp (Loop sparams pat e1 form e3 _) _ ->
          let (e2fv, e2ident) = formVars form
           in go (loopInitExp e1)
                <> ( (e2fv <> go e3)
                       `freeWithoutL` (sparams <> patNames pat <> e2ident)
                   )
          where
            formVars (For v e2) = (go e2, [identName v])
            formVars (ForIn p e2) = (go e2, patNames p)
            formVars (While e2) = (go e2, mempty)
        AppExp (BinOp (qn, _) _ (e1, _) (e2, _) _) _ ->
          FV (S.singleton (qualLeaf qn))
            <> go e1
            <> go e2
        Project _ e _ _ -> go e
        AppExp (LetWith id1 id2 steps e1 e2 _) _ ->
          ident id2
            <> foldMap updateStep steps
            <> go e1
            <> (go e2 `freeWithout` S.singleton (identName id1))
        AppExp (Index e idxs _) _ -> go e <> foldMap dimIndex idxs
        Update e1 steps e2 _ _ ->
          go e1 <> foldMap updateStep steps <> go e2
        Assert e1 e2 _ _ -> go e1 <> go e2
        Constr _ es _ _ -> foldMap go es
        Attr _ e _ -> go e
        AppExp (Match e cs _) _ -> go e <> foldMap caseFV cs
          where
            caseFV (CasePat p eCase _) =
              (freeInPat p <> go eCase)
                `freeWithoutL` patNames p

    updateStep (UpdateStepSlice idxs) = foldMap dimIndex idxs
    updateStep (UpdateStepField _) = mempty

    dimIndex (DimFix e) = go e
    dimIndex (DimSlice me1 me2 me3) = foldMap (foldMap go) [me1, me2, me3]

-- | Free variables in pattern (including types of the bound identifiers).
freeInPat :: Pat (TypeBase Size o) -> FV
freeInPat = foldMap freeInType

-- | Free variables in the type (meaning those that are used in size expression).
freeInType :: TypeBase Size o -> FV
freeInType t =
  case t of
    Array _ s a ->
      freeInType (Scalar a) <> foldMap freeInExp (shapeDims s)
    Scalar (Record fs) ->
      foldMap freeInType fs
    Scalar Prim {} ->
      mempty
    Scalar (Sum cs) ->
      foldMap (foldMap freeInType) cs
    Scalar (Arrow _ v _ t1 (RetType dims t2)) ->
      FV . S.filter (\k -> notV v k && notElem k dims) $
        unFV (freeInType t1 <> freeInType t2)
    Scalar (TypeVar _ _ targs) ->
      foldMap typeArgDims targs
  where
    typeArgDims (TypeArgDim d) = freeInExp d
    typeArgDims (TypeArgType at) = freeInType at

    notV Unnamed = const True
    notV (Named v) = (/= v)
