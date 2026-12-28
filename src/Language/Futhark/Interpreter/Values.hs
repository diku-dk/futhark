-- | The value representation used in the interpreter.
--
-- Kept simple and free of unnecessary operational details (in
-- particular, no references to the interpreter monad).
module Language.Futhark.Interpreter.Values
  ( -- * Shapes
    Shape (..),
    ValueShape,
    typeShape,
    invalidArrayShape,

    -- * Values
    Value (..),
    valueShape,
    arrayValueShape,
    prettyValue,
    valueText,
    valueAccum,
    valueAccumLM,
    fromTuple,
    arrayLength,
    isEmptyArray,
    prettyEmptyArray,
    toArray,
    toArray',
    toTuple,

    -- * Conversion
    getV,
    putV,
    putVAs,
    fromDataValue,
    toDataValue,
    asByteString,
  )
where

import Control.Monad.Identity
import Data.Array
import Data.ByteString qualified as BS
import Data.List (genericLength)
import Data.Map qualified as M
import Data.Maybe
import Data.Monoid hiding (Sum)
import Data.Text qualified as T
import Data.Vector.Storable qualified as SVec
import Futhark.Data qualified as V
import Futhark.Util (chunk, mapAccumLM)
import Futhark.Util.Pretty
import Language.Futhark hiding (Shape, matchDims)
import Language.Futhark.Interpreter.AD qualified as AD
import Language.Futhark.Interpreter.FFI.ServerM (ValueRef)
import Language.Futhark.Primitive qualified as P
import Prelude hiding (break, mod)

prettyRecord :: (a -> Doc ann) -> M.Map Name a -> Doc ann
prettyRecord p m
  | Just vs <- areTupleFields m =
      parens $ align $ vsep $ punctuate comma $ map p vs
  | otherwise =
      braces $ align $ vsep $ punctuate comma $ map field $ M.toList m
  where
    field (k, v) = pretty k <+> equals <+> p v

-- | A shape is a tree to accomodate the case of records.  It is
-- parameterised over the representation of dimensions.
data Shape d
  = ShapeDim d (Shape d)
  | ShapeLeaf
  | ShapeRecord (M.Map Name (Shape d))
  | ShapeSum (M.Map Name [Shape d])
  deriving (Eq, Show, Functor, Foldable, Traversable)

-- | The shape of an array.
type ValueShape = Shape Int64

instance (Pretty d) => Pretty (Shape d) where
  pretty ShapeLeaf = mempty
  pretty (ShapeDim d s) = brackets (pretty d) <> pretty s
  pretty (ShapeRecord m) = prettyRecord pretty m
  pretty (ShapeSum cs) =
    mconcat (punctuate " | " cs')
    where
      ppConstr (name, fs) = sep $ ("#" <> pretty name) : map pretty fs
      cs' = map ppConstr $ M.toList cs

-- | The dimensions of an array in a value of this shape that is not valid, if
-- there is one. An array is valid if its dimensions are nonnegative and the
-- product of the nonzero ones fits in an @i64@.
invalidArrayShape :: ValueShape -> Maybe [Int64]
invalidArrayShape = go []
  where
    go ds (ShapeDim d s) = go (d : ds) s
    go ds ShapeLeaf
      | valid ds = Nothing
      | otherwise = Just $ reverse ds
    go ds (ShapeRecord fs) = listToMaybe $ mapMaybe (go ds) $ M.elems fs
    go ds (ShapeSum cs) = listToMaybe $ foldMap (mapMaybe (go ds)) $ M.elems cs
    valid ds =
      all (>= 0) ds
        && product (map (max 1 . toInteger) ds) <= toInteger (maxBound :: Int64)

emptyShape :: ValueShape -> Bool
emptyShape (ShapeDim d s) = d == 0 || emptyShape s
emptyShape _ = False

typeShape :: TypeBase d o -> Shape d
typeShape (Array _ shape et) =
  foldr ShapeDim (typeShape (Scalar et)) $ shapeDims shape
typeShape (Scalar (Record fs)) =
  ShapeRecord $ M.map typeShape fs
typeShape (Scalar (Sum cs)) =
  ShapeSum $ M.map (map typeShape) cs
typeShape t
  | Just t' <- isAccType t =
      typeShape t'
  | otherwise =
      ShapeLeaf

-- | A Futhark value as produced and used by the interpreter. Some of these
-- represent semantically meaningful Futhark values, while others represent
-- internal operational things that should never be returned by an interpreter
-- entry point, but can be observed in its intermediate stage (e.g. when using
-- breakpoints to access the environment).
data Value m
  = -- | A primitive value.
    ValuePrim !PrimValue
  | -- | An array, with explicit shape. The shape is the full shape of the
    -- value, including element shape.
    ValueArray ValueShape !(Array Int (Value m))
  | -- | A record, which also subsumes tuples.
    ValueRecord (M.Map Name (Value m))
  | -- | A function value.
    ValueFun (Value m -> m (Value m))
  | -- | A sum value.
    ValueSum ValueShape Name [Value m]
  | -- | Internal value: an accumulator. Represented by the shape, the update
    -- function, and the array.
    ValueAcc ValueShape (Value m -> Value m -> m (Value m)) !(Array Int (Value m))
  | -- | Internal value: A primitive value with added information used in
    -- automatic differentiation
    ValueAD AD.Depth AD.ADVariable
  | -- | A lazy reference to a value on a Futhark Server. These can be returned
    -- by the interpreter, although the only sane way to use them for anything
    -- is to retrieve them.
    --
    -- We store the full shape locally, along with the indexes applied so far.
    ValueLazyFFI ValueShape ValueRef [Int64]

instance Show (Value m) where
  show (ValuePrim v) = "ValuePrim " <> show v <> ""
  show (ValueArray shape vs) = unwords ["ValueArray", "(" <> show shape <> ")", "(" <> show vs <> ")"]
  show (ValueRecord fs) = "ValueRecord " <> "(" <> show fs <> ")"
  show (ValueSum shape c vs) = unwords ["ValueSum", "(" <> show shape <> ")", show c, "(" <> show vs <> ")"]
  show ValueFun {} = "ValueFun _"
  show ValueAcc {} = "ValueAcc _"
  show (ValueAD d v) = unwords ["ValueAD", show d, show v]
  show (ValueLazyFFI shape _ os) = unwords ["ValueLazyFFI", show shape, "_", show os]

instance Eq (Value m) where
  x == y
    | Just x' <- primalValue x,
      Just y' <- primalValue y =
        P.doCmpEq x' y'
  ValueArray _ x == ValueArray _ y = x == y
  ValueRecord x == ValueRecord y = x == y
  ValueSum _ n1 vs1 == ValueSum _ n2 vs2 = n1 == n2 && vs1 == vs2
  ValueAcc _ _ x == ValueAcc _ _ y = x == y
  _ == _ = False

prettyValueWith :: (PrimValue -> Doc a) -> Value m -> Doc a
prettyValueWith pprPrim = pprPrec 0
  where
    pprPrec _ (ValuePrim v) = pprPrim v
    pprPrec _ (ValueArray _ a) =
      let elements = elems a -- [Value]
          separator = case elements of
            ValueArray _ _ : _ -> vsep
            _ -> hsep
       in brackets $ align $ separator $ punctuate comma $ map pprElem elements
    pprPrec _ (ValueRecord m) = prettyRecord (pprPrec 0) m
    pprPrec _ ValueFun {} = "#<fun>"
    pprPrec _ ValueAcc {} = "#<acc>"
    pprPrec p (ValueSum _ n vs) =
      parensIf (p > (0 :: Int)) $ "#" <> sep (pretty n : map (pprPrec 1) vs)
    pprPrec _ (ValueAD _ v) = pprPrim $ putV $ AD.varPrimal v
    pprPrec _ (ValueLazyFFI {}) = "#<ffi_ref>"
    pprElem v@ValueArray {} = pprPrec 0 v
    pprElem v = group $ pprPrec 0 v

-- | Convert to a core primitive value.
getV :: PrimValue -> P.PrimValue
getV (SignedValue x) = P.IntValue x
getV (UnsignedValue x) = P.IntValue x
getV (FloatValue x) = P.FloatValue x
getV (BoolValue x) = P.BoolValue x

-- | Convert from a core primitive value, treating integers as signed.
putV :: P.PrimValue -> PrimValue
putV (P.IntValue x) = SignedValue x
putV (P.FloatValue x) = FloatValue x
putV (P.BoolValue x) = BoolValue x
putV P.UnitValue = BoolValue True

-- | Convert from a core primitive value, giving integers the signedness of
-- the given type.
putVAs :: PrimType -> P.PrimValue -> PrimValue
putVAs (Unsigned _) (P.IntValue x) = UnsignedValue x
putVAs _ v = putV v

primalValue :: Value m -> Maybe P.PrimValue
primalValue (ValuePrim v) = Just $ getV v
primalValue (ValueAD _ v) = Just $ AD.varPrimal v
primalValue _ = Nothing

-- | Prettyprint value.
prettyValue :: Value m -> Doc a
prettyValue = prettyValueWith pprPrim
  where
    pprPrim (UnsignedValue (Int8Value v)) = pretty (fromIntegral v :: Word8)
    pprPrim (UnsignedValue (Int16Value v)) = pretty (fromIntegral v :: Word16)
    pprPrim (UnsignedValue (Int32Value v)) = pretty (fromIntegral v :: Word32)
    pprPrim (UnsignedValue (Int64Value v)) = pretty (fromIntegral v :: Word64)
    pprPrim (SignedValue (Int8Value v)) = pretty v
    pprPrim (SignedValue (Int16Value v)) = pretty v
    pprPrim (SignedValue (Int32Value v)) = pretty v
    pprPrim (SignedValue (Int64Value v)) = pretty v
    pprPrim (BoolValue True) = "true"
    pprPrim (BoolValue False) = "false"
    pprPrim (FloatValue (Float16Value v)) = pprFloat "f16." v
    pprPrim (FloatValue (Float32Value v)) = pprFloat "f32." v
    pprPrim (FloatValue (Float64Value v)) = pprFloat "f64." v
    pprFloat t v
      | isInfinite v, v >= 0 = t <> "inf"
      | isInfinite v, v < 0 = "-" <> t <> "inf"
      | isNaN v = t <> "nan"
      | otherwise = pretty $ show v

-- | The value in the textual format.
valueText :: Value m -> T.Text
valueText = docText . prettyValueWith pretty

-- | The shape of a value.
valueShape :: Value m -> ValueShape
valueShape (ValueArray shape _) = shape
valueShape (ValueAcc shape _ _) = shape
valueShape (ValueRecord fs) = ShapeRecord $ M.map valueShape fs
valueShape (ValueSum shape _ _) = shape
valueShape (ValueLazyFFI shape _ os) = unDim shape $ length os
  where
    unDim s 0 = s
    unDim (ShapeDim _ cshp) n | n > 0 = unDim cshp $ n - 1
    unDim _ _ = error $ "Invalid offsets " ++ show os ++ " of shape " ++ show shape
valueShape _ = ShapeLeaf

-- | Retrieve the part of the value shape that corresponds to outer array
-- dimensions. This is used for reporting shapes in those cases where the full
-- shape is not important, namely in indexing errors.
arrayValueShape :: Value m -> ValueShape
arrayValueShape = outer . valueShape
  where
    outer (ShapeDim d s) = ShapeDim d $ outer s
    outer _ = ShapeLeaf

-- TODO: Perhaps there is some clever way to reuse the code between
-- valueAccum and valueAccumLM
valueAccum :: (a -> Value m -> (a, Value m)) -> a -> Value m -> (a, Value m)
valueAccum f i = runIdentity . valueAccumLM f' i
  where
    f' acc v = pure $ f acc v

valueAccumLM :: (Monad f) => (a -> Value m -> f (a, Value m)) -> a -> Value m -> f (a, Value m)
valueAccumLM f i v@(ValuePrim {}) = f i v
valueAccumLM f i v@(ValueAD {}) = f i v
valueAccumLM f i (ValueRecord m) = do
  (a, b) <- mapAccumLM (valueAccumLM f) i m
  pure (a, ValueRecord b)
valueAccumLM f i (ValueArray s a) = do
  -- TODO: This could probably be better
  -- Transform into a map
  let m = M.fromList $ assocs a
  -- Accumulate over the map
  (i', m') <- mapAccumLM (valueAccumLM f) i m
  -- Transform back into an array and return
  let a' = array (bounds a) (M.toList m')
  pure (i', ValueArray s a')
valueAccumLM f i (ValueSum shape c vs) = do
  (a, vs') <- mapAccumLM (valueAccumLM f) i vs
  pure (a, ValueSum shape c vs')
valueAccumLM _ _ v = error $ "valueAccum not implemented for " ++ show v

-- | Does the value correspond to an empty array?
isEmptyArray :: Value m -> Bool
isEmptyArray = emptyShape . valueShape

-- | String representation of an empty array with the provided element
-- type.  This is pretty ad-hoc - don't expect good results unless the
-- element type is a primitive.
prettyEmptyArray :: TypeBase () NoMode -> Value m -> T.Text
prettyEmptyArray t v =
  "empty(" <> dims (valueShape v) <> prettyText t' <> ")"
  where
    t' = stripArray (arrayRank t) t
    dims (ShapeDim n rowshape) =
      "[" <> prettyText n <> "]" <> dims rowshape
    dims _ = ""

toArray :: ValueShape -> [Value m] -> Value m
toArray shape vs = ValueArray shape (listArray (0, length vs - 1) vs)

toArray' :: ValueShape -> [Value m] -> Value m
toArray' rowshape vs = ValueArray shape (listArray (0, length vs - 1) vs)
  where
    shape = ShapeDim (genericLength vs) rowshape

arrayLength :: (Integral int) => Array Int (Value m) -> int
arrayLength = fromIntegral . (+ 1) . snd . bounds

toTuple :: [Value m] -> Value m
toTuple = ValueRecord . M.fromList . zip tupleFieldNames

fromTuple :: Value m -> Maybe [Value m]
fromTuple (ValueRecord m) = areTupleFields m
fromTuple _ = Nothing

fromDataShape :: V.Vector Int -> ValueShape
fromDataShape = foldr (ShapeDim . fromIntegral) ShapeLeaf . SVec.toList

fromDataValueWith ::
  (SVec.Storable a) =>
  (a -> PrimValue) ->
  SVec.Vector Int ->
  SVec.Vector a ->
  Value m
fromDataValueWith f shape vector
  | SVec.null shape = ValuePrim $ f $ SVec.head vector
  | SVec.null vector =
      toArray (fromDataShape shape) $
        replicate (SVec.head shape) (fromDataValueWith f shape' vector)
  | otherwise =
      toArray (fromDataShape shape)
        . map (fromDataValueWith f shape' . SVec.fromList)
        $ chunk (SVec.product shape') (SVec.toList vector)
  where
    shape' = SVec.tail shape

-- | Convert a Futhark value in the externally observable data format
-- to an interpreter value.
fromDataValue :: V.Value -> Value m
fromDataValue (V.I8Value shape vector) =
  fromDataValueWith (SignedValue . Int8Value) shape vector
fromDataValue (V.I16Value shape vector) =
  fromDataValueWith (SignedValue . Int16Value) shape vector
fromDataValue (V.I32Value shape vector) =
  fromDataValueWith (SignedValue . Int32Value) shape vector
fromDataValue (V.I64Value shape vector) =
  fromDataValueWith (SignedValue . Int64Value) shape vector
fromDataValue (V.U8Value shape vector) =
  fromDataValueWith (UnsignedValue . Int8Value . fromIntegral) shape vector
fromDataValue (V.U16Value shape vector) =
  fromDataValueWith (UnsignedValue . Int16Value . fromIntegral) shape vector
fromDataValue (V.U32Value shape vector) =
  fromDataValueWith (UnsignedValue . Int32Value . fromIntegral) shape vector
fromDataValue (V.U64Value shape vector) =
  fromDataValueWith (UnsignedValue . Int64Value . fromIntegral) shape vector
fromDataValue (V.F16Value shape vector) =
  fromDataValueWith (FloatValue . Float16Value) shape vector
fromDataValue (V.F32Value shape vector) =
  fromDataValueWith (FloatValue . Float32Value) shape vector
fromDataValue (V.F64Value shape vector) =
  fromDataValueWith (FloatValue . Float64Value) shape vector
fromDataValue (V.BoolValue shape vector) =
  fromDataValueWith BoolValue shape vector

-- | Convert a value to a value in the externally observable data format, which
-- must have the given data format type. Only primitives and arrays of
-- primitives can be converted, and the type is needed because the shape and
-- element type of an empty array cannot be determined from the value alone. It
-- is an error to pass a value that resides on a server, which must be fetched
-- (see 'Language.Futhark.Interpreter.FFI.Push.getLazy') first.
toDataValue :: V.ValueType -> Value m -> V.Value
toDataValue (V.ValueType dims pt) v
  | product dims /= length vs =
      error $
        "toDataValue: "
          <> show (length vs)
          <> " values do not fill an array of shape "
          <> show dims
  | otherwise =
      case pt of
        V.I8 -> V.I8Value shape $ conv $ P.valueIntegral . asInt
        V.I16 -> V.I16Value shape $ conv $ P.valueIntegral . asInt
        V.I32 -> V.I32Value shape $ conv $ P.valueIntegral . asInt
        V.I64 -> V.I64Value shape $ conv $ P.valueIntegral . asInt
        V.U8 -> V.U8Value shape $ conv $ P.valueIntegral . asInt
        V.U16 -> V.U16Value shape $ conv $ P.valueIntegral . asInt
        V.U32 -> V.U32Value shape $ conv $ P.valueIntegral . asInt
        V.U64 -> V.U64Value shape $ conv $ P.valueIntegral . asInt
        V.F16 -> V.F16Value shape $ conv asF16
        V.F32 -> V.F32Value shape $ conv asF32
        V.F64 -> V.F64Value shape $ conv asF64
        V.Bool -> V.BoolValue shape $ conv asBool
  where
    shape = SVec.fromList dims
    conv :: (SVec.Storable a) => (PrimValue -> a) -> SVec.Vector a
    conv f = SVec.fromList $ map f vs
    -- The elements of the value, in row-major order.
    vs = prims v
    prims (ValuePrim p) = [p]
    prims (ValueAD _ var) = [putV $ AD.varPrimal var]
    prims (ValueArray _ arr) = concatMap prims $ elems arr
    prims v' = error $ "toDataValue: cannot convert " <> show v'
    asInt (SignedValue x) = x
    asInt (UnsignedValue x) = x
    asInt p = wrong "an integer" p
    asF16 (FloatValue (Float16Value x)) = x
    asF16 p = wrong "an f16" p
    asF32 (FloatValue (Float32Value x)) = x
    asF32 p = wrong "an f32" p
    asF64 (FloatValue (Float64Value x)) = x
    asF64 p = wrong "an f64" p
    asBool (BoolValue x) = x
    asBool p = wrong "a bool" p
    wrong what p =
      error $ "toDataValue: expected " <> what <> ", but found " <> show p

-- | If the value represents an array of type @[]u8@, then return those bytes.
asByteString :: Value m -> Maybe BS.ByteString
asByteString (ValueArray _ vals) = BS.pack <$> mapM asU8 (elems vals)
  where
    asU8 (ValuePrim (UnsignedValue (Int8Value x))) = Just $ fromIntegral x
    asU8 _ = Nothing
asByteString _ = Nothing
