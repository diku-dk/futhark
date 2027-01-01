{-# LANGUAGE LambdaCase #-}

-- | Facilities for answering queries about a program, such as "what
-- appears at this source location", or "where is this name bound".
-- The intent is that this is used as a building block for IDE-like
-- functionality.
module Language.Futhark.Query
  ( BoundTo (..),
    boundLoc,
    AtPos (..),
    atPos,
    Pos (..),
    allBindings,
    directBindings,
    termBindingType,
    TermBinding (..),
    TermBindSrc (..),
    TermFunData (..),
  )
where

import Control.Monad
import Control.Monad.State
import Data.List (find, unsnoc)
import Data.Map qualified as M
import Futhark.Util.Loc (Loc (..), Pos (..), contains)
import Language.Futhark
import Language.Futhark.Semantic
import Language.Futhark.Traversals
import System.FilePath.Posix qualified as Posix

type TypeAscription = TypeExp (ExpBase Info VName) VName

data TermBindSrc
  = -- | Term was bound where a pattern is allowed
    TermBindPat
  | -- | Term was bound with a let
    TermBindLet
  | -- | term was bound where only an identifier is allowed
    TermBindId
  | -- | term was bound inside another pattern
    TermBindNested
  deriving (Eq, Show)

data TermFunData
  = TermFunData
  { termFunType :: StructType,
    termFunRetType :: ResRetType,
    termFunAscription :: Maybe TypeAscription,
    -- I wanted to remove the @Maybe@ but @Loc@ always includes a @NoLoc@ case
    termFunArgEnd :: Maybe Pos,
    termFunTypeArgEnd :: Maybe Pos,
    termFunNameEnd :: Maybe Pos,
    termFunTypeParams :: [TypeParamBase VName]
  }
  deriving (Eq, Show)

data TermBinding
  = -- | The bound term is a size type
    TermSize
  | -- | Inferred Type, Ascripted type
    TermVar TermBindSrc StructType (Maybe TypeAscription)
  | -- | The bound term is a function
    TermFun TermFunData
  deriving (Eq, Show)

termBindingType :: TermBinding -> TypeBase Size NoMode
termBindingType = \case
  TermSize -> Scalar (Prim (Signed Int64))
  TermVar _ t _ -> t
  TermFun tf_data -> termFunType tf_data

-- | What a name is bound to.
data BoundTo
  = -- | inferred type, optional ascription from source
    BoundTerm TermBinding Loc
  | BoundModule Loc
  | BoundModuleType Loc
  | BoundType Loc
  deriving (Eq, Show)

instance Located BoundTo where
  locOf :: BoundTo -> Loc
  locOf = boundLoc

data Def = DefBound BoundTo | DefIndirect VName
  deriving (Eq, Show)

type Defs = M.Map VName Def

-- | Where was a bound variable actually bound?  That is, what is the
-- location of its definition?
boundLoc :: BoundTo -> Loc
boundLoc (BoundTerm _ loc) = loc
boundLoc (BoundModule loc) = loc
boundLoc (BoundModuleType loc) = loc
boundLoc (BoundType loc) = loc

sizeDefs :: SizeBinder VName -> Defs
sizeDefs (SizeBinder v loc) =
  M.singleton v $ DefBound $ BoundTerm TermSize (locOf loc)

patternDefs ::
  TermBindSrc ->
  Pat (TypeBase Size o) ->
  Defs
patternDefs bindSrc (Id vn (Info t) loc) =
  M.singleton vn $ DefBound $ BoundTerm tvar (locOf loc)
  where
    tvar = TermVar bindSrc (toStruct t) Nothing
patternDefs _ (TuplePat pats _) =
  mconcat $ map (patternDefs TermBindNested) pats
patternDefs _ (RecordPat fields _) =
  mconcat $ map (patternDefs TermBindNested . snd) fields
patternDefs bindSrc (PatParens pat _) = patternDefs bindSrc pat
patternDefs bindSrc (PatAttr _ pat _) = patternDefs bindSrc pat
patternDefs _ Wildcard {} = mempty
patternDefs _ PatLit {} = mempty
patternDefs bindSrc (PatAscription (Id vn (Info t) idLoc) texp _) =
  M.singleton vn $ DefBound $ BoundTerm tvar (locOf idLoc)
  where
    tvar = TermVar bindSrc (toStruct t) (Just texp)
patternDefs bindSrc (PatAscription pat _ _) =
  patternDefs bindSrc pat
patternDefs _ (PatConstr _ _ pats _) =
  mconcat $ map (patternDefs TermBindPat) pats

typeParamDefs :: TypeParamBase VName -> Defs
typeParamDefs (TypeParamDim vn loc) =
  M.singleton vn $ DefBound $ BoundTerm TermSize (locOf loc)
typeParamDefs (TypeParamType _ vn loc) =
  M.singleton vn $ DefBound $ BoundType $ locOf loc

expDefs :: Exp -> Defs
expDefs e =
  execState (astMap mapper e) extra
  where
    mapper =
      identityMapper {mapOnExp = onExp}
    onExp e' = do
      modify (<> expDefs e')
      pure e'

    identDefs (Ident v (Info vt) vloc) =
      M.singleton v $
        DefBound $
          BoundTerm (TermVar TermBindId (toStruct vt) Nothing) $
            locOf vloc

    extra =
      case e of
        AppExp (Match _ cases _) _ ->
          foldMap (\(CasePat pat _ _) -> patternDefs TermBindPat pat) cases
        AppExp (LetPat sizes pat _ _ _) _ ->
          foldMap sizeDefs sizes <> patternDefs TermBindLet pat
        Lambda params _ _ _ _ ->
          mconcat $ map (patternDefs TermBindPat) params
        AppExp (LetFun (name, name_loc) (tparams, params, tasc, Info ret, _) _ loc) _ ->
          let name_t = funType params ret
              tfun =
                TermFun $
                  TermFunData
                    { termFunType = name_t,
                      termFunRetType = ret,
                      termFunAscription = tasc,
                      termFunArgEnd = start_pos,
                      termFunNameEnd = name_end,
                      termFunTypeParams = tparams,
                      termFunTypeArgEnd = do
                        (_, last_type_arg) <- unsnoc tparams
                        case locOf last_type_arg of
                          NoLoc -> Nothing
                          Loc _ end -> Just end
                    }
              name_end = case locOf name_loc of
                NoLoc -> Nothing
                Loc _ end_pos -> Just end_pos
              start_pos = do
                (_, last_arg) <- unsnoc params
                case locOf last_arg of
                  NoLoc -> Nothing
                  Loc _ end -> Just end
           in M.singleton name (DefBound $ BoundTerm tfun (locOf loc))
                <> mconcat (map typeParamDefs tparams)
                <> mconcat (map (patternDefs TermBindPat) params)
        AppExp (LetWith v _ _ _ _ _) _ ->
          identDefs v
        AppExp (Loop _ merge _ form _ _) _ ->
          patternDefs TermBindPat merge
            <> case form of
              For i _ -> identDefs i
              ForIn pat _ -> patternDefs TermBindLet pat
              While {} -> mempty
        _ ->
          mempty

valBindDefs :: ValBind -> Defs
valBindDefs vbind =
  M.insert (valBindName vbind) (DefBound $ BoundTerm term_fun (locOf vbind)) $
    mconcat (map typeParamDefs (valBindTypeParams vbind))
      <> mconcat (map (patternDefs TermBindPat) (valBindParams vbind))
      <> expDefs (valBindBody vbind)
  where
    term_fun =
      TermFun $
        TermFunData
          { termFunType =
              funType (valBindParams vbind) $ unInfo $ valBindRetType vbind,
            termFunRetType = unInfo $ valBindRetType vbind,
            termFunAscription = valBindRetDecl vbind,
            termFunArgEnd = args_end,
            termFunNameEnd = name_end_pos,
            termFunTypeParams = valBindTypeParams vbind,
            termFunTypeArgEnd = do
              (_, last_type_arg) <- unsnoc $ valBindTypeParams vbind
              locPos $ locOf last_type_arg
          }
    args_end = locPos . locOf . snd =<< unsnoc (valBindParams vbind)
    name_end_pos = locPos . locOf . valBindNameLoc $ vbind
    locPos NoLoc = Nothing
    locPos (Loc _ e) = Just e

typeBindDefs :: TypeBind -> Defs
typeBindDefs tbind =
  M.insert (typeAlias tbind) (DefBound $ BoundType $ locOf tbind) $
    foldMap typeParamDefs (typeParams tbind)

modParamDefs :: ModParam -> Defs
modParamDefs (ModParam p se _ loc) =
  M.singleton p (DefBound $ BoundModule $ locOf loc)
    <> modTypeExpDefs se

modExpDefs :: ModExp -> Defs
modExpDefs ModVar {} =
  mempty
modExpDefs (ModParens me _) =
  modExpDefs me
modExpDefs ModImport {} =
  mempty
modExpDefs (ModDecs decs _) =
  mconcat $ map decDefs decs
modExpDefs (ModApply e1 e2 (Info p_substs) (Info substs) _) =
  modExpDefs e1 <> modExpDefs e2 <> M.map (DefIndirect . toArg) substs
  where
    -- A name that comes from a module parameter is really bound in the argument.
    toArg v = M.findWithDefault v v p_substs
modExpDefs (ModAscript e se (Info substs) _) =
  modExpDefs e <> M.map DefIndirect substs <> modTypeExpDefs se
modExpDefs (ModLambda p ret e _) =
  modParamDefs p <> foldMap retDefs ret <> modExpDefs e
  where
    retDefs (se, Info substs) = M.map DefIndirect substs <> modTypeExpDefs se

modBindDefs :: ModBind -> Defs
modBindDefs mbind =
  M.singleton (modName mbind) (DefBound $ BoundModule $ locOf mbind)
    <> mconcat (map modParamDefs (modParams mbind))
    <> modExpDefs (modExp mbind)
    <> case modType mbind of
      Nothing -> mempty
      Just (se, Info substs) ->
        M.map DefIndirect substs <> modTypeExpDefs se

specDefs :: Spec -> Defs
specDefs spec =
  case spec of
    ValSpec v tparams texp (Info t) _ loc ->
      let vdef = DefBound $ BoundTerm tval (locOf loc)
          tval = TermVar TermBindId t (Just texp)
       in M.insert v vdef $ mconcat (map typeParamDefs tparams)
    TypeAbbrSpec tbind -> typeBindDefs tbind
    TypeSpec _ v _ _ loc ->
      M.singleton v $ DefBound $ BoundType $ locOf loc
    ModSpec v se _ loc ->
      M.singleton v (DefBound $ BoundModuleType $ locOf loc)
        <> modTypeExpDefs se
    IncludeSpec se _ _ -> modTypeExpDefs se

modTypeExpDefs :: ModTypeExp -> Defs
modTypeExpDefs se =
  case se of
    ModTypeVar _ (Info substs) _ -> M.map DefIndirect substs
    ModTypeParens e _ -> modTypeExpDefs e
    ModTypeSpecs specs _ -> mconcat $ map specDefs specs
    ModTypeWith e (TypeRef _ tparams _ _) _ ->
      modTypeExpDefs e <> foldMap typeParamDefs tparams
    ModTypeArrow _ e1 e2 _ -> modTypeExpDefs e1 <> modTypeExpDefs e2

sigBindDefs :: ModTypeBind -> Defs
sigBindDefs sbind =
  M.singleton (modTypeName sbind) (DefBound $ BoundModuleType $ locOf sbind)
    <> modTypeExpDefs (modTypeExp sbind)

decDefs :: Dec -> Defs
decDefs (ValDec vbind) = valBindDefs vbind
decDefs (TypeDec vbind) = typeBindDefs vbind
decDefs (ModDec mbind) = modBindDefs mbind
decDefs (ModTypeDec mbind) = sigBindDefs mbind
decDefs (OpenDec me _ _) = modExpDefs me
decDefs (LocalDec dec _) = decDefs dec
decDefs ImportDec {} = mempty

-- | All bindings of everything in the program.
progDefs :: Prog -> Defs
progDefs = mconcat . map decDefs . progDecs

importDefs :: Imports -> Defs
importDefs = mconcat . map (progDefs . fileProg . snd)

-- | What every name in the program is bound to.  Names produced by module
-- ascription or application map to the original binding, meaning that several
-- names can have the same binding.
allBindings :: Imports -> M.Map VName BoundTo
allBindings imports = M.mapMaybe forward defs
  where
    defs = importDefs imports
    forward (DefBound x) = Just x
    forward (DefIndirect v) = forward =<< M.lookup v defs

-- | Like 'allBindings', but contains only those names that are bound directly
-- in the source program, such that each binding occurs once.
directBindings :: Imports -> M.Map VName BoundTo
directBindings = M.mapMaybe direct . importDefs
  where
    direct (DefBound x) = Just x
    direct DefIndirect {} = Nothing

data RawAtPos = RawAtName (QualName VName) Loc

atPosInTypeExp :: TypeExp Exp VName -> Pos -> Maybe RawAtPos
atPosInTypeExp te pos =
  case te of
    TEVar qn loc -> do
      guard $ loc `contains` pos
      Just $ RawAtName qn $ locOf loc
    TEParens te' _ ->
      atPosInTypeExp te' pos
    TETuple es _ ->
      msum $ map (`atPosInTypeExp` pos) es
    TERecord fields _ ->
      msum $ map ((`atPosInTypeExp` pos) . snd) fields
    TEArray dim te' _ ->
      atPosInTypeExp te' pos `mplus` inDim dim
    TEStar te' _ ->
      atPosInTypeExp te' pos
    TEApply e1 arg _ ->
      atPosInTypeExp e1 pos `mplus` inArg arg
    TEArrow _ e1 e2 _ ->
      atPosInTypeExp e1 pos `mplus` atPosInTypeExp e2 pos
    TESum cs _ ->
      msum $ map (`atPosInTypeExp` pos) $ concatMap snd cs
    TEDim _ t _ ->
      atPosInTypeExp t pos
  where
    inArg (TypeArgExpSize dim) = inDim dim
    inArg (TypeArgExpType e2) = atPosInTypeExp e2 pos
    inDim (SizeExp e _) = atPosInExp e pos
    inDim SizeExpAny {} = Nothing

atPosInPat :: Pat (TypeBase Size o) -> Pos -> Maybe RawAtPos
atPosInPat (Id vn _ loc) pos = do
  guard $ loc `contains` pos
  Just $ RawAtName (qualName vn) $ locOf loc
atPosInPat (TuplePat pats _) pos =
  msum $ map (`atPosInPat` pos) pats
atPosInPat (RecordPat fields _) pos =
  msum $ map ((`atPosInPat` pos) . snd) fields
atPosInPat (PatParens pat _) pos =
  atPosInPat pat pos
atPosInPat (PatAttr _ pat _) pos =
  atPosInPat pat pos
atPosInPat (PatAscription pat te _) pos =
  atPosInPat pat pos `mplus` atPosInTypeExp te pos
atPosInPat (PatConstr _ _ pats _) pos =
  msum $ map (`atPosInPat` pos) pats
atPosInPat PatLit {} _ = Nothing
atPosInPat Wildcard {} _ = Nothing

-- | Is the position at this specific name?
atPosInName :: QualName VName -> SrcLoc -> Pos -> Maybe RawAtPos
atPosInName qn loc pos = do
  guard $ loc `contains` pos
  Just $ RawAtName qn $ locOf loc

atPosInIdent :: Ident t -> Pos -> Maybe RawAtPos
atPosInIdent v = atPosInName (qualName $ identName v) (identSrcLoc v)

-- | Look at those names that are part of the expression itself, including in
-- its patterns and type expressions, but not in its subexpressions.
atPosInExpNames :: Exp -> Pos -> Maybe RawAtPos
atPosInExpNames expr pos =
  case expr of
    -- All the value cases are TODO - we need another RawAtPos constructor.
    Var qn _ loc -> atPosInName qn loc pos
    QualParens (qn, loc) _ _ -> atPosInName qn loc pos
    OpSection qn _ loc -> atPosInName qn loc pos
    RecordLit fields _ -> msum $ map inField fields
    Ascript _ te _ -> inTypeExp te
    Coerce _ te _ _ -> inTypeExp te
    Lambda params _ ret _ _ -> inPats params `mplus` (inTypeExp =<< ret)
    AppExp e _ ->
      case e of
        BinOp (qn, loc) _ _ _ _ -> atPosInName qn loc pos
        LetPat _ pat _ _ _ -> atPosInPat pat pos
        LetFun _ (_, params, ret, _, _) _ _ ->
          inPats params `mplus` (inTypeExp =<< ret)
        LetWith a b _ _ _ _ -> atPosInIdent a pos `mplus` atPosInIdent b pos
        Loop _ merge _ form _ _ -> atPosInPat merge pos `mplus` inForm form
        Match _ cases _ -> msum $ fmap inCase cases
        _ -> Nothing
    _ -> Nothing
  where
    inTypeExp = (`atPosInTypeExp` pos)
    inPats = msum . map (`atPosInPat` pos)
    inField (RecordFieldImplicit (L loc v) _ _) =
      atPosInName (qualName v) (srclocOf loc) pos
    inField RecordFieldExplicit {} = Nothing
    inForm (For i _) = atPosInIdent i pos
    inForm (ForIn pat _) = atPosInPat pat pos
    inForm While {} = Nothing
    inCase (CasePat pat _ _) = atPosInPat pat pos

atPosInExp :: Exp -> Pos -> Maybe RawAtPos
atPosInExp e pos = do
  guard $ e `contains` pos
  atPosInExpNames e pos `mplus` inSubExps
  where
    -- Use the Either monad for short-circuiting for efficiency. The first hit
    -- is going to be the only one.
    inSubExps =
      either Just (const Nothing) $ astMap (identityMapper {mapOnExp = onExp}) e
    onExp e' = maybe (Right e') Left $ atPosInExp e' pos

atPosInModExp :: ModExp -> Pos -> Maybe RawAtPos
atPosInModExp (ModVar qn loc) pos = do
  guard $ loc `contains` pos
  Just $ RawAtName qn $ locOf loc
atPosInModExp (ModParens me _) pos =
  atPosInModExp me pos
atPosInModExp ModImport {} _ =
  Nothing
atPosInModExp (ModDecs decs _) pos =
  msum $ map (`atPosInDec` pos) decs
atPosInModExp (ModApply e1 e2 _ _ _) pos =
  atPosInModExp e1 pos `mplus` atPosInModExp e2 pos
atPosInModExp (ModAscript e se _ _) pos =
  atPosInModExp e pos `mplus` atPosInModTypeExp se pos
atPosInModExp (ModLambda p ret e _) pos =
  atPosInModParam p pos
    `mplus` ((`atPosInModTypeExp` pos) . fst =<< ret)
    `mplus` atPosInModExp e pos

atPosInModParam :: ModParam -> Pos -> Maybe RawAtPos
atPosInModParam = atPosInModTypeExp . modParamType

atPosInSpec :: Spec -> Pos -> Maybe RawAtPos
atPosInSpec spec pos =
  case spec of
    ValSpec _ _ te _ _ _ -> atPosInTypeExp te pos
    TypeAbbrSpec tbind -> atPosInTypeBind tbind pos
    TypeSpec {} -> Nothing
    ModSpec _ se _ _ -> atPosInModTypeExp se pos
    IncludeSpec se _ _ -> atPosInModTypeExp se pos

atPosInModTypeExp :: ModTypeExp -> Pos -> Maybe RawAtPos
atPosInModTypeExp se pos =
  case se of
    ModTypeVar qn _ loc -> do
      guard $ loc `contains` pos
      Just $ RawAtName qn $ locOf loc
    ModTypeParens e _ -> atPosInModTypeExp e pos
    ModTypeSpecs specs _ -> msum $ map (`atPosInSpec` pos) specs
    ModTypeWith e (TypeRef (qn, loc) _ te _) _ ->
      atPosInModTypeExp e pos
        `mplus` atPosInTypeExp te pos
        `mplus` atPosInName qn loc pos
    ModTypeArrow _ e1 e2 _ -> atPosInModTypeExp e1 pos `mplus` atPosInModTypeExp e2 pos

atPosInValBind :: ValBind -> Pos -> Maybe RawAtPos
atPosInValBind vbind pos =
  msum (map (`atPosInPat` pos) (valBindParams vbind))
    `mplus` atPosInExp (valBindBody vbind) pos
    `mplus` join (atPosInTypeExp <$> valBindRetDecl vbind <*> pure pos)

atPosInTypeBind :: TypeBind -> Pos -> Maybe RawAtPos
atPosInTypeBind = atPosInTypeExp . typeExp

atPosInModBind :: ModBind -> Pos -> Maybe RawAtPos
atPosInModBind (ModBind _ params sig e _ _) pos =
  msum (map (`atPosInModParam` pos) params)
    `mplus` atPosInModExp e pos
    `mplus` case sig of
      Nothing -> Nothing
      Just (se, _) -> atPosInModTypeExp se pos

atPosInModTypeBind :: ModTypeBind -> Pos -> Maybe RawAtPos
atPosInModTypeBind = atPosInModTypeExp . modTypeExp

atPosInDec :: Dec -> Pos -> Maybe RawAtPos
atPosInDec dec pos = do
  guard $ dec `contains` pos
  case dec of
    ValDec vbind -> atPosInValBind vbind pos
    TypeDec tbind -> atPosInTypeBind tbind pos
    ModDec mbind -> atPosInModBind mbind pos
    ModTypeDec sbind -> atPosInModTypeBind sbind pos
    OpenDec e _ _ -> atPosInModExp e pos
    LocalDec dec' _ -> atPosInDec dec' pos
    ImportDec {} -> Nothing

atPosInProg :: Prog -> Pos -> Maybe RawAtPos
atPosInProg prog pos =
  msum $ map (`atPosInDec` pos) (progDecs prog)

containingModule :: Imports -> Pos -> Maybe FileModule
containingModule imports (Pos file _ _ _) =
  snd <$> find ((== file') . fst) imports
  where
    file' = mkInitialImport $ fst $ Posix.splitExtension file

-- | Information about what is at the given source location.
data AtPos = AtName (QualName VName) (Maybe BoundTo) Loc
  deriving (Eq, Show)

-- | Information about what's at the given source position.  Returns
-- 'Nothing' if there is nothing there, including if the source
-- position is invalid.
atPos :: Imports -> Pos -> Maybe AtPos
atPos imports pos = do
  prog <- fileProg <$> containingModule imports pos
  RawAtName qn loc <- atPosInProg prog pos
  Just $ AtName qn (qualLeaf qn `M.lookup` allBindings imports) loc
