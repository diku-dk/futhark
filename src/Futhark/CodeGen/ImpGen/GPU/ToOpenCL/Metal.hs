{-# LANGUAGE QuasiQuotes #-}

-- | The parts of the translation in "Futhark.CodeGen.ImpGen.GPU.ToOpenCL"
-- that are specific to Metal.  The kernels are generated as OpenCL C,
-- and then adjusted to be valid Metal Shading Language: the macros in
-- @prelude.metal@ take care of most differences, but a few require
-- rewriting the code itself.
module Futhark.CodeGen.ImpGen.GPU.ToOpenCL.Metal
  ( metalKernel,
    metalDeviceFun,
  )
where

import Data.Bifunctor (first)
import Data.Maybe
import Data.Text qualified as T
import Futhark.CodeGen.Backends.GenericC.Pretty
import Futhark.CodeGen.Backends.SimpleRep ()
import Futhark.CodeGen.ImpCode.OpenCL (Name)
import Futhark.Error (compilerLimitationS)
import Language.C.Quote.OpenCL qualified as C
import Language.C.Syntax qualified as C

-- | Metal kernels take their arguments as a struct in buffer 0 (see
-- @FUTHARK_KERNEL_PARAMS@ in @prelude.metal@), which we unpack into
-- local variables of the same names as the OpenCL kernel parameters.
-- The MSL attributes on the kernel parameters cannot be expressed
-- with language-c-quote, so we print the function header ourselves.
-- The body is the OpenCL kernel body, from which we remove the jumps
-- with 'eliminateGotos'.
metalKernel :: Name -> T.Text -> [C.Param] -> [C.BlockItem] -> T.Text
metalKernel name attribute params body =
  definitionsText [[C.cedecl|struct $id:args_struct { $sdecls:fields };|]]
    <> attribute
    <> ("void " <> idText (C.toIdent name mempty))
    <> ("(FUTHARK_KERNEL_PARAMS(" <> args_struct <> "))\n")
    <> stmText [C.cstm|{ $items:unpack $items:(eliminateGotos body) }|]
  where
    args_struct = idText (C.toIdent name mempty) <> "_args"
    (fields, unpack) = unzip $ map field params
    field (C.Param (Just v) spec decl loc) =
      let t = C.Type spec decl loc
       in ( [C.csdecl|$ty:t $id:v;|],
            [C.citem|$ty:t $id:v = futhark_args->$id:v;|]
          )
    field p = error $ "metalKernel: unnamed parameter " <> show p

-- | Metal requires an address space on every pointer, and does not
-- support @goto@ (and hence labels).  The only unqualified pointers
-- in device functions are the parameters for return values, which
-- point to private memory.
metalDeviceFun :: (C.Definition, C.Func) -> (C.Definition, C.Func)
metalDeviceFun
  ( C.DecDef (C.InitGroup dspec attrs [C.Init v (C.Proto d ps ploc) asm ini iattrs iloc] gloc) dloc,
    C.Func fspec fv fd fps body floc
    )
    | any (itemAny isGoto) body =
        compilerLimitationS "Metal does not support failing GPU functions with jumps."
    | otherwise =
        ( C.DecDef (C.InitGroup dspec attrs [C.Init v (C.Proto d (onParams ps) ploc) asm ini iattrs iloc] gloc) dloc,
          C.Func fspec fv fd (onParams fps) (map unlabel body) floc
        )
    where
      onParams (C.Params ps' variadic loc) = C.Params (map onParam ps') variadic loc
      onParam (C.Param p (C.DeclSpec st quals ts sloc) decl@C.Ptr {} loc)
        | not $ any isAddressSpace quals =
            C.Param p (C.DeclSpec st (C.TCLprivate mempty : quals) ts sloc) decl loc
      onParam p = p
      isAddressSpace C.TCLprivate {} = True
      isAddressSpace C.TCLlocal {} = True
      isAddressSpace C.TCLglobal {} = True
      isAddressSpace C.TCLconstant {} = True
      isAddressSpace _ = False
      unlabel (C.BlockStm (C.Label _ _ s _)) = C.BlockStm s
      unlabel item = item
metalDeviceFun _ = error "metalDeviceFun: unexpected function definition."

-- | A failing thread jumps to the next error label (see
-- 'Futhark.CodeGen.Backends.GenericC.Monad.errorLabel'), which is at
-- an 'ErrorSync', where all threads of the block check whether one of
-- them failed, before the handler of an 'OnFailure', or at the end of
-- the kernel.  Metal has no @goto@, so we eliminate the jumps from
-- the kernel body: a failing thread instead sets the private flag
-- @futhark_failed@, which guards all following statements up to the
-- next synchronisation point (the statement with a label), and which
-- is made part of the condition of any loop that does not contain a
-- synchronisation point, such that the thread leaves the loop.  The
-- synchronisation points themselves are always executed, so the
-- failing thread still takes part in the barrier, after which all
-- threads of the block return.
--
-- Since all threads return at a synchronisation point if any of them
-- has failed, the flag is false after it.  We track whether a failure
-- may be pending, such that code that cannot be reached by a failed
-- thread is not guarded.
--
-- A barrier may occur between a failure and its synchronisation
-- point, and the label may even be inside a branch that comes later.
-- This happens only for failures in code that is executed
-- identically by all threads of a block (such as the block-level
-- part of an intrablock kernel), so the threads also skip the
-- barrier together, and then remain failed until they reach a
-- synchronisation point or the end of the kernel.
--
-- We leave loops through their condition rather than with @break@,
-- such that a loop has a single exit whether or not a thread fails.
eliminateGotos :: [C.BlockItem] -> [C.BlockItem]
eliminateGotos body =
  [[C.citem|bool futhark_failed = false;|] | any (itemAny isGoto) body']
    ++ fst (onItems False body')
  where
    body' = structureHandlers body

    -- The first argument is whether a failure may have happened since
    -- the last synchronisation point.  Also returns whether a failure
    -- may be pending after the items.
    onItems pending [] = ([], pending)
    onItems pending items@(x : xs)
      | C.BlockStm (C.Label _ _ s _) <- x =
          let (s', pending') = onStm False s
           in C.BlockStm s' `cons` onItems pending' xs
      | itemAny isLabel x =
          let (x', pending') = onItem pending x
           in x' `cons` onItems pending' xs
      | pending =
          let (guarded, rest) = break (itemAny isLabel) items
              -- Declarations must remain visible after the guard,
              -- unless nothing executes after it.
              (decls, guarded')
                | returns rest = ([], guarded)
                | otherwise = mconcat $ map hoistDecl guarded
              guarded'' = fst $ onItems False guarded'
              (rest', pending') = onItems True rest
           in ( decls ++ [C.citem|if (!futhark_failed) { $items:guarded'' }|] : rest',
                pending'
              )
      | C.BlockStm C.Goto {} <- x =
          -- Whatever follows up to the next label is unreachable.
          fst (onItem False x) `cons` onItems True (dropWhile (not . itemAny isLabel) xs)
      | itemAny isGoto x =
          -- A handler must directly follow what it handles.
          let (handlers, xs') = span isHandler xs
              (x', pending') = onItem False x
              (rest, pending'') = onItems pending' xs'
           in (x' : handlers ++ rest, pending'')
      | otherwise = x `cons` onItems False xs

    cons x (xs, pending) = (x : xs, pending)

    -- Is this the end of the kernel?
    returns = all nothing
    nothing (C.BlockStm (C.Label _ _ (C.Exp Nothing _) _)) = True
    nothing (C.BlockStm C.EscStm {}) = True
    nothing _ = False

    onItem pending (C.BlockStm s) =
      let (s', pending') = onStm pending s in (C.BlockStm s', pending')
    onItem pending item = (item, pending)

    onStm _ (C.Goto _ _) =
      ([C.cstm|futhark_failed = true;|], True)
    onStm _ (C.Label _ _ s _) =
      onStm False s
    onStm pending (C.Block items loc) =
      let (items', pending') = onItems pending items
       in (C.Block items' loc, pending')
    onStm pending (C.If e t f loc) =
      let (t', pending_t) = onStm pending t
          (f', pending_f) = maybe (Nothing, pending) (first Just . onStm pending) f
       in (C.If e t' f' loc, pending_t || pending_f)
    onStm pending (C.Comment c s loc) =
      let (s', pending') = onStm pending s in (C.Comment c s' loc, pending')
    onStm pending (C.For ini cond inc s loc) =
      let (s', leave, pending') = onLoopBody pending s
          cond'
            | leave = Just $ maybe notFailed (notFailed `andAlso`) cond
            | otherwise = cond
       in (C.For ini cond' inc s' loc, pending')
    onStm pending (C.While e s loc) =
      let (s', leave, pending') = onLoopBody pending s
          e' = if leave then notFailed `andAlso` e else e
       in (C.While e' s' loc, pending')
    onStm pending (C.DoWhile s e loc) =
      let (s', leave, pending') = onLoopBody pending s
          e' = if leave then notFailed `andAlso` e else e
       in (C.DoWhile s' e' loc, pending')
    onStm pending s = (s, pending)

    notFailed = [C.cexp|!futhark_failed|]
    andAlso x y = [C.cexp|$exp:x && $exp:y|]

    -- An iteration of a loop that contains a synchronisation point
    -- may start with a failure pending from the previous iteration,
    -- and the loop must not be left, as all threads must reach the
    -- synchronisation point.  A loop without one is left by a thread
    -- that has failed: the rest of the iteration is guarded, and the
    -- second result is whether the flag must be part of the loop
    -- condition.
    onLoopBody pending (C.Block items loc)
      | any (itemAny isLabel) items =
          let pending_in = pending || snd (onItems pending items)
              (items', pending_out) = onItems pending_in items
           in (C.Block items' loc, False, pending_in || pending_out)
      | otherwise =
          let (items', pending_out) = onItems False items
           in (C.Block items' loc, pending_out, pending || pending_out)
    onLoopBody pending s =
      onLoopBody pending $ C.Block [C.BlockStm s] mempty

    -- Split a declaration into an uninitialised declaration and
    -- assignments.
    hoistDecl (C.BlockDecl (C.InitGroup (C.DeclSpec st quals ts sloc) attrs inits loc)) =
      ( [ C.BlockDecl $
            C.InitGroup
              (C.DeclSpec st (filter (not . isConst) quals) ts sloc)
              attrs
              [C.Init v d asm Nothing iattrs iloc | C.Init v d asm _ iattrs iloc <- inits]
              loc
        ],
        mapMaybe assign inits
      )
    hoistDecl item = ([], [item])
    assign (C.Init v _ _ (Just (C.ExpInitializer e _)) _ _) =
      Just [C.citem|$id:v = $exp:e;|]
    assign (C.Init _ _ _ Nothing _ _) =
      Nothing
    assign _ =
      compilerLimitationS "eliminateGotos: cannot hoist initialiser."
    isConst C.Tconst {} = True
    isConst _ = False

-- | An 'OnFailure' is compiled to
--
-- @
-- { body }
-- goto no_failure;
-- failure: ;
-- { handler }
-- goto outer_failure;
-- no_failure: ;
-- @
--
-- where the failures in the body jump to @failure@.  This is the only
-- jump that is not a failure, and these are the only labels that are
-- not synchronisation points.  We turn them into
--
-- @
-- { body }
-- if (futhark_failed) { handler }
-- @
--
-- which leaves the failure pending, so it continues to the next
-- synchronisation point.  The handler itself cannot fail.
structureHandlers :: [C.BlockItem] -> [C.BlockItem]
structureHandlers
  ( C.BlockStm (C.Goto no_failure _)
      : C.BlockStm C.Label {}
      : C.BlockStm handler
      : C.BlockStm C.Goto {}
      : C.BlockStm (C.Label no_failure' _ (C.Exp Nothing _) _)
      : rest
    )
    | no_failure == no_failure' =
        [C.citem|if (futhark_failed) $stm:(inStm handler)|] : structureHandlers rest
structureHandlers (C.BlockStm s : rest) =
  C.BlockStm (inStm s) : structureHandlers rest
structureHandlers (item : rest) =
  item : structureHandlers rest
structureHandlers [] = []

inStm :: C.Stm -> C.Stm
inStm (C.Label l attrs s loc) = C.Label l attrs (inStm s) loc
inStm (C.Block items loc) = C.Block (structureHandlers items) loc
inStm (C.If e t f loc) = C.If e (inStm t) (inStm <$> f) loc
inStm (C.Comment c s loc) = C.Comment c (inStm s) loc
inStm (C.For ini cond inc s loc) = C.For ini cond inc (inStm s) loc
inStm (C.While e s loc) = C.While e (inStm s) loc
inStm (C.DoWhile s e loc) = C.DoWhile (inStm s) e loc
inStm s = s

-- | Is this a handler produced by 'structureHandlers'?
isHandler :: C.BlockItem -> Bool
isHandler (C.BlockStm (C.If (C.Var (C.Id "futhark_failed" _) _) _ Nothing _)) = True
isHandler _ = False

isGoto, isLabel :: C.Stm -> Bool
isGoto C.Goto {} = True
isGoto _ = False
isLabel C.Label {} = True
isLabel _ = False

-- | Does any statement in this item satisfy the predicate?
itemAny :: (C.Stm -> Bool) -> C.BlockItem -> Bool
itemAny p (C.BlockStm s) = stmAny p s
itemAny _ _ = False

-- | Does this statement, or any statement nested in it, satisfy the
-- predicate?
stmAny :: (C.Stm -> Bool) -> C.Stm -> Bool
stmAny p s = p s || any (stmAny p) (children s)
  where
    children (C.Label _ _ s' _) = [s']
    children (C.Case _ s' _) = [s']
    children (C.Default s' _) = [s']
    children (C.Block items _) = [s' | C.BlockStm s' <- items]
    children (C.If _ t f _) = t : maybeToList f
    children (C.Switch _ s' _) = [s']
    children (C.While _ s' _) = [s']
    children (C.DoWhile s' _ _) = [s']
    children (C.For _ _ _ s' _) = [s']
    children (C.Comment _ s' _) = [s']
    children _ = []
