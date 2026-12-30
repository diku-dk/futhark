{-# LANGUAGE TypeFamilies #-}

module Futhark.AD.Rev.Loop (diffLoop, stripmineStms) where

import Control.Monad
import Data.List ((\\))
import Data.Map qualified as M
import Data.Maybe
import Futhark.AD.Rev.Monad
import Futhark.Analysis.Alias qualified as Alias
import Futhark.Analysis.PrimExp.Convert
import Futhark.Builder
import Futhark.Error (compilerLimitation)
import Futhark.IR.Aliases (consumedInStms)
import Futhark.IR.SOACS
import Futhark.Tools
import Futhark.Transform.Rename
import Futhark.Transform.Substitute
import Futhark.Util (traverseFold)

-- | A convenience function to bring the components of a for-loop into
-- scope and throw an error if the passed 'Exp' is not a for-loop.
bindForLoop ::
  (PrettyRep rep) =>
  Exp rep ->
  ( [(Param (FParamInfo rep), SubExp)] ->
    LoopForm ->
    VName ->
    IntType ->
    SubExp ->
    Body rep ->
    a
  ) ->
  a
bindForLoop (Loop val_pats form@(ForLoop i it bound) body) f =
  f val_pats form i it bound body
bindForLoop e _ = error $ "bindForLoop: not a for-loop:\n" <> prettyString e

-- | A convenience function to rename a for-loop and then bind the
-- renamed components.
renameForLoop ::
  (MonadFreshNames m, Renameable rep, PrettyRep rep) =>
  Exp rep ->
  ( Exp rep ->
    [(Param (FParamInfo rep), SubExp)] ->
    LoopForm ->
    VName ->
    IntType ->
    SubExp ->
    Body rep ->
    m a
  ) ->
  m a
renameForLoop loop f = renameExp loop >>= \loop' -> bindForLoop loop' (f loop')

-- | Is the loop a while-loop?
isWhileLoop :: Exp rep -> Bool
isWhileLoop (Loop _ WhileLoop {} _) = True
isWhileLoop _ = False

-- | Augments a while-loop to also compute the number of iterations.
computeWhileIters :: Exp SOACS -> ADM SubExp
computeWhileIters (Loop val_pats (WhileLoop b) body) = do
  bound_v <- newVName "bound"
  let t = Prim $ IntType Int64
      bound_param = Param mempty bound_v t
  bound_init <- letSubExp "bound_init" $ zeroExp t
  body' <- localScope (scopeOfFParams [bound_param]) $
    buildBody_ $ do
      bound_plus_one <-
        let one = Constant $ IntValue $ intValue Int64 (1 :: Int)
         in letSubExp "bound+1" $ BasicOp $ BinOp (Add Int64 OverflowUndef) (Var bound_v) one
      addStms $ bodyStms body
      pure (pure (subExpRes bound_plus_one) <> bodyResult body)
  val_pats' <- mapM copyConsumedInit val_pats
  res <- letTupExp' "loop" $ Loop ((bound_param, bound_init) : val_pats') (WhileLoop b) body'
  pure $ head res
  where
    -- The for-loop that replaces the while-loop also uses the initial values.
    copyConsumedInit (p, Var v)
      | consuming (paramDeclType p) =
          (p,) <$> letSubExp "while_init_copy" (BasicOp $ Replicate mempty $ Var v)
    copyConsumedInit val_pat = pure val_pat
computeWhileIters e = error $ "convertWhileIters: not a while-loop:\n" <> prettyString e

-- | Converts a 'WhileLoop' into a 'ForLoop'. Requires that the
-- surrounding 'Loop' is annotated with a @#[bound(n)]@ attribute,
-- where @n@ is an upper bound on the number of iterations of the
-- while-loop. The resulting for-loop will execute for @n@ iterations on
-- all inputs, so the tighter the bound the better.
convertWhileLoop :: SubExp -> Exp SOACS -> ADM (Exp SOACS)
convertWhileLoop bound_se (Loop val_pats (WhileLoop cond) body) =
  localScope (scopeOfFParams $ map fst val_pats) $ do
    i <- newVName "i"
    body' <-
      eBody
        [ eIf
            (pure $ BasicOp $ SubExp $ Var cond)
            (pure body)
            (resultBodyM $ map (Var . paramName . fst) val_pats)
        ]
    pure $ Loop val_pats (ForLoop i Int64 bound_se) body'
convertWhileLoop _ e = error $ "convertWhileLoopBound: not a while-loop:\n" <> prettyString e

-- | @nestifyLoop n bound loop@ transforms a loop into a depth-@n@ loop nest
-- of @bound@-iteration loops. This transformation does not preserve
-- the original semantics of the loop: @n@ and @bound@ may be arbitrary and have
-- no relation to the number of iterations of @loop@.
nestifyLoop ::
  SubExp ->
  Integer ->
  Exp SOACS ->
  ADM (Exp SOACS)
nestifyLoop bound_se = nestifyLoop'
  where
    nestifyLoop' n loop = bindForLoop loop nestify
      where
        nestify val_pats _form i it _bound body
          | n > 1 = do
              renameForLoop loop $ \_loop' val_pats' _form' i' it' _bound' body' -> do
                let loop_params = map fst val_pats
                    loop_params' = map fst val_pats'
                    loop_inits' = map (Var . paramName) loop_params
                    val_pats'' = zip loop_params' loop_inits'
                outer_body <-
                  buildBody_ $ do
                    stride <-
                      letSubExp "stride" . BasicOp $
                        BinOp (UPow it) bound_se (intConst it (n - 1))
                    offset <-
                      letSubExp "offset" . BasicOp $
                        BinOp (Mul it OverflowUndef) stride (Var i)

                    inner_body <- insertStmsM $ do
                      i_inner <-
                        letExp "i_inner" . BasicOp $
                          BinOp (Add it OverflowUndef) offset (Var i')
                      pure $ substituteNames (M.singleton i' i_inner) body'

                    inner_loop <-
                      letTupExp "inner_loop"
                        =<< nestifyLoop'
                          (n - 1)
                          (Loop val_pats'' (ForLoop i' it' bound_se) inner_body)
                    pure $ varsRes inner_loop
                pure $ Loop val_pats (ForLoop i it bound_se) outer_body
          | n == 1 =
              pure $ Loop val_pats (ForLoop i it bound_se) body
          | otherwise = pure loop

-- | @stripmine n pat loop@ stripmines a loop into a depth-@n@ loop nest.
-- An additional @bound - (floor(bound^(1/n)))^n@-iteration remainder loop is
-- inserted after the stripmined loop which executes the remaining iterations
-- so that the stripmined loop is semantically equivalent to the original loop.
stripmine :: Integer -> Pat Type -> Exp SOACS -> ADM (Stms SOACS)
stripmine n pat loop = do
  bindForLoop loop $ \_val_pats _form _i it bound _body -> do
    let n_root = Constant $ FloatValue $ floatValue Float64 (1 / fromIntegral n :: Double)
    bound_nonneg <-
      letSubExp "bound_nonneg" . BasicOp $ BinOp (SMax it) bound (intConst it 0)
    bound_float <- letSubExp "bound_f64" $ BasicOp $ ConvOp (UIToFP it Float64) bound_nonneg
    bound' <- letSubExp "bound" $ BasicOp $ BinOp (FPow Float64) bound_float n_root
    bound_int <- letSubExp "bound_int" $ BasicOp $ ConvOp (FPToUI Float64 it) bound'
    total_iters <-
      letSubExp "total_iters" . BasicOp $
        BinOp (UPow it) bound_int (Constant $ IntValue $ intValue it n)
    remain_iters <-
      letSubExp "remain_iters" $ BasicOp $ BinOp (Sub it OverflowUndef) bound_nonneg total_iters
    mined_loop <- nestifyLoop bound_int n loop
    pat' <- renamePat pat
    renameForLoop loop $ \_loop val_pats' _form' i' it' _bound' body' -> do
      remain_body <- insertStmsM $ do
        i_remain <-
          letExp "i_remain" . BasicOp $
            BinOp (Add it OverflowUndef) total_iters (Var i')
        pure $ substituteNames (M.singleton i' i_remain) body'
      let loop_params_rem = map fst val_pats'
          loop_inits_rem = map (Var . patElemName) $ patElems pat'
          val_pats_rem = zip loop_params_rem loop_inits_rem
          remain_loop = Loop val_pats_rem (ForLoop i' it' remain_iters) remain_body
      collectStms_ $ do
        letBind pat' mined_loop
        letBind pat remain_loop

-- | Stripmines a statement. Only has an effect when the statement's
-- expression is a for-loop with a @#[stripmine(n)]@ attribute, where
-- @n@ is the nesting depth.
stripmineStm :: Stm SOACS -> ADM (Stms SOACS)
stripmineStm stm@(Let pat aux loop@(Loop _ ForLoop {} _)) =
  case nums of
    (n : _) -> stripmine n pat loop
    _ -> pure $ oneStm stm
  where
    extractNum (AttrComp "stripmine" [AttrInt n]) = Just n
    extractNum _ = Nothing
    nums = catMaybes $ mapAttrs extractNum $ stmAuxAttrs aux
stripmineStm stm = pure $ oneStm stm

stripmineStms :: Stms SOACS -> ADM (Stms SOACS)
stripmineStms = traverseFold stripmineStm

-- | Is the value of this loop parameter saved on the tape in every iteration?
-- Otherwise the reverse loop uses its final value.  Parameters with the
-- @true_dep@ attribute are not saved, and neither are accumulators, which
-- cannot be stored in arrays.  The reverse loop uses an accumulator only in
-- recomputed updates, which are dead code (see Note [Adjoints of
-- accumulators]).
savedOnTape :: Param DeclType -> Bool
savedOnTape p = case paramDec p of
  Acc {} -> False
  _ -> not $ inAttrs (AttrName "true_dep") $ paramAttrs p

-- | Forward pass transformation of a loop. This includes modifying the loop
-- to save the loop values at each iteration onto a tape as well as copying
-- any consumed arrays in the loop's body and consuming said copies in lieu of
-- the originals (which will be consumed later in the reverse pass).
fwdLoop :: Pat Type -> StmAux () -> Exp SOACS -> ADM ()
fwdLoop pat aux loop =
  bindForLoop loop $ \val_pats form i _it bound body -> do
    bound64 <- asIntS Int64 bound
    let loop_params = map fst val_pats
        dont_copy_params = filter (not . savedOnTape) loop_params
        dont_copy = map paramName dont_copy_params
        loop_params_to_copy = loop_params \\ dont_copy_params

    empty_saved_array <-
      forM loop_params_to_copy $ \p ->
        letSubExp (baseName (paramName p) <> "_empty_saved")
          =<< eBlank (arrayOf (paramDec p) (Shape [bound64]) NoMode)

    (body', (saved_pats, saved_params)) <- buildBody $
      localScope (scopeOfFParams loop_params) $
        localScope (scopeOfLoopForm form) $ do
          copy_substs <- copyConsumedArrsInBody dont_copy body
          addStms $ bodyStms body
          i_i64 <- asIntS Int64 $ Var i
          (saved_updates, saved_pats_params) <- fmap unzip $
            forM loop_params_to_copy $ \p -> do
              let v = paramName p
                  t = paramDec p
              saved_param_v <- newVName $ baseName v <> "_saved"
              saved_pat_v <- newVName $ baseName v <> "_saved"
              setLoopTape v saved_pat_v
              let saved_param = Param mempty saved_param_v $ arrayOf t (Shape [bound64]) Consume
                  saved_pat = PatElem saved_pat_v $ arrayOf t (Shape [bound64]) NoMode
              saved_update <-
                localScope (scopeOfFParams [saved_param])
                  $ letInPlace
                    (baseName v <> "_saved_update")
                    saved_param_v
                    (fullSlice (fromDecl $ paramDec saved_param) [DimFix i_i64])
                  $ substituteNames copy_substs
                  $ BasicOp
                  $ SubExp
                  $ Var v
              pure (saved_update, (saved_pat, saved_param))
          pure (bodyResult body <> varsRes saved_updates, unzip saved_pats_params)

    let pat' = pat <> Pat saved_pats
        val_pats' = val_pats <> zip saved_params empty_saved_array
    addStm $ Let pat' aux $ Loop val_pats' form body'

-- | Construct a loop value-pattern for the adjoint of the given variable.  The
-- parameter is consumed, and the adjoint may alias other adjoints, so the
-- initial value is a copy.
valPatAdj :: VName -> ADM (Param DeclType, SubExp)
valPatAdj v = do
  v_adj <- adjVName v
  init_adj <- copyIfArray =<< lookupAdjVal v
  t <- lookupType init_adj
  pure (Param mempty v_adj (toDecl t Consume), Var init_adj)

valPatAdjs :: LoopInfo [VName] -> ADM (LoopInfo [(Param DeclType, SubExp)])
valPatAdjs = (mapM . mapM) valPatAdj

-- | Reverses a loop by substituting the loop index.
reverseIndices :: Exp SOACS -> ADM (Substitutions, Stms SOACS)
reverseIndices loop = do
  bindForLoop loop $ \_val_pats form i it bound _body -> do
    bound_minus_one <-
      localScope (scopeOfLoopForm form) $
        let one = Constant $ IntValue $ intValue it (1 :: Int)
         in letSubExp "bound-1" $ BasicOp $ BinOp (Sub it OverflowUndef) bound one

    (i_rev, i_stms) <- collectStms $
      localScope (scopeOfLoopForm form) $ do
        letExp (baseName i <> "_rev") $
          BasicOp $
            BinOp (Sub it OverflowWrap) bound_minus_one (Var i)

    pure (M.singleton i i_rev, i_stms)

-- | Returns a substitution which substitutes values in the reverse
-- loop body with values from the tape.
restore :: Stms SOACS -> [Param DeclType] -> VName -> ADM Substitutions
restore stms_adj loop_params' i' =
  M.fromList . catMaybes <$> mapM f loop_params'
  where
    dont_copy =
      map paramName $ filter (not . savedOnTape) loop_params'
    f p
      | v `notElem` dont_copy = do
          m_vs <- lookupLoopTape v
          case m_vs of
            Nothing -> pure Nothing
            Just vs -> do
              vs_t <- lookupType vs
              i_i64' <- asIntS Int64 $ Var i'
              v' <- letExp "restore" $ BasicOp $ Index vs $ fullSlice vs_t [DimFix i_i64']
              t <- lookupType v
              v'' <- case (t, v `elem` consumed) of
                (Array {}, True) ->
                  letExp "restore_copy" $ BasicOp $ Replicate mempty $ Var v'
                _ -> pure v'
              pure $ Just (v, v'')
      | otherwise = pure Nothing
      where
        v = paramName p
        consumed = namesToList $ consumedInStms $ fst $ Alias.analyseStms mempty stms_adj

-- | A type to keep track of and seperate values corresponding to different
-- parts of the loop.
data LoopInfo a = LoopInfo
  { loopRes :: a,
    loopFree :: a
  }
  deriving (Functor, Foldable, Traversable, Show)

-- | Transforms a for-loop into its reverse-mode derivative.
revLoop :: (Stms SOACS -> ADM ()) -> Pat Type -> Exp SOACS -> ADM ()
revLoop diffStms pat loop =
  bindForLoop loop $ \val_pats _form _i _it _bound _body ->
    renameForLoop loop $
      \loop' val_pats' form' i' _it' _bound' body' -> do
        let loop_params = map fst val_pats
            (loop_params', loop_vals') = unzip val_pats'
            loop_vnames =
              LoopInfo
                { loopRes = map patElemName $ patElems pat,
                  loopFree = namesToList $ freeIn loop'
                }

        renameLoopTape $ M.fromList $ zip (map paramName loop_params) (map paramName loop_params')

        (i_subst, i_stms) <- reverseIndices loop'

        val_pat_adjs <- valPatAdjs loop_vnames
        let val_pat_adjs_list = concat val_pat_adjs
            adj_params = map (paramName . fst)

        (loop_adjs, stms_adj) <- collectStms $
          localScope (scopeOfLoopForm form' <> scopeOfFParams (map fst val_pat_adjs_list <> loop_params')) $ do
            addStms i_stms
            (loop_adjs, stms_adj) <- collectStms $
              subAD $ do
                zipWithM_ insAdj (loopFree loop_vnames) $
                  adj_params (loopFree val_pat_adjs)
                zipWithM_ updateSubExpAdj (map resSubExp $ bodyResult body') $
                  adj_params (loopRes val_pat_adjs)
                diffStms $ bodyStms body'

                loop_res_adjs <- mapM (lookupAdjVal . paramName) loop_params'
                loop_free_adjs <- mapM lookupAdjVal $ loopFree loop_vnames

                pure $
                  LoopInfo
                    { loopRes = loop_res_adjs,
                      loopFree = loop_free_adjs
                    }
            (substs, restore_stms) <-
              collectStms $ restore stms_adj loop_params' i'
            addStms $ substituteNames i_subst restore_stms
            addStms $ substituteNames i_subst $ substituteNames substs stms_adj
            pure loop_adjs

        inScopeOf stms_adj $
          localScope (scopeOfFParams $ map fst val_pat_adjs_list) $ do
            let body_adj = mkBody stms_adj $ varsRes $ concat loop_adjs
                restore_true_deps = M.fromList $
                  flip mapMaybe (zip loop_params' $ patElems pat) $ \(p, pe) ->
                    if not $ savedOnTape p
                      then Just (paramName p, patElemName pe)
                      else Nothing
            adjs' <-
              letTupExp "loop_adj" $
                substituteNames restore_true_deps $
                  Loop val_pat_adjs_list form' body_adj
            let (loop_res_adjs, loop_free_adjs) =
                  splitAt (length $ loopRes loop_adjs) adjs'
            returnSweepCode $ do
              zipWithM_ insAdj (loopFree loop_vnames) loop_free_adjs
              zipWithM_ updateSubExpAdj loop_vals' loop_res_adjs

-- | Transforms a loop into its reverse-mode derivative.
diffLoop :: (Stms SOACS -> ADM ()) -> Pat Type -> StmAux () -> Exp SOACS -> ADM () -> ADM ()
diffLoop diffStms pat aux loop m
  | Loop val_pats _ _ <- loop,
    let params = namesFromList $ map (paramName . fst) val_pats,
    any (namesIntersect params . freeIn . paramType . fst) val_pats =
      compilerLimitation . addProvenance (stmAuxLoc aux) $
        "Cannot reverse-mode differentiate a loop whose parameters may change size between iterations."
  | isWhileLoop loop =
      let getBound (AttrComp "bound" [AttrInt b]) = Just b
          getBound _ = Nothing
          bounds = catMaybes $ mapAttrs getBound $ stmAuxAttrs aux
       in case bounds of
            (bound : _) -> do
              let bound_se = Constant $ IntValue $ intValue Int64 bound
              for_loop <- convertWhileLoop bound_se loop
              diffLoop diffStms pat aux for_loop m
            _ -> do
              bound <- computeWhileIters loop
              for_loop <- convertWhileLoop bound =<< renameExp loop
              diffLoop diffStms pat aux for_loop m
  | otherwise = do
      fwdLoop pat aux loop
      m
      revLoop diffStms pat loop
