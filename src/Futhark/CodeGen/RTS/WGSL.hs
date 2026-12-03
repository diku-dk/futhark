{-# LANGUAGE TemplateHaskell #-}

-- | Code snippets used by the WebGPU backend as part of WGSL shaders.
module Futhark.CodeGen.RTS.WGSL
  ( atomics,
    wgslPrelude,
    lmadCopy,
    mapTranspose,
    mapTransposeLowHeight,
    mapTransposeLowWidth,
    mapTransposeSmall,
    mapTransposeLarge,
  )
where

import Data.FileEmbed
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Futhark.Primitive (FloatType (..), PrimType (..))

-- | @rts/wgsl/scalar.wgsl@
scalar :: T.Text
scalar = $(embedStringFile "rts/wgsl/scalar.wgsl")
{-# NOINLINE scalar #-}

-- | @rts/wgsl/scalar8.wgsl@
scalar8 :: T.Text
scalar8 = $(embedStringFile "rts/wgsl/scalar8.wgsl")
{-# NOINLINE scalar8 #-}

-- | @rts/wgsl/scalar16.wgsl@
scalar16 :: T.Text
scalar16 = $(embedStringFile "rts/wgsl/scalar16.wgsl")
{-# NOINLINE scalar16 #-}

-- | @rts/wgsl/scalar32.wgsl@
scalar32 :: T.Text
scalar32 = $(embedStringFile "rts/wgsl/scalar32.wgsl")
{-# NOINLINE scalar32 #-}

-- | @rts/wgsl/scalar64.wgsl@
scalar64 :: T.Text
scalar64 = $(embedStringFile "rts/wgsl/scalar64.wgsl")
{-# NOINLINE scalar64 #-}

-- | @rts/wgsl/atomics.wgsl@
atomicsGlobal :: T.Text
atomicsGlobal = $(embedStringFile "rts/wgsl/atomics.wgsl")
{-# NOINLINE atomicsGlobal #-}

-- | @rts/wgsl/atomics_f16.wgsl@
atomicsF16Global :: T.Text
atomicsF16Global = $(embedStringFile "rts/wgsl/atomics_f16.wgsl")
{-# NOINLINE atomicsF16Global #-}

-- | @rts/wgsl/scalar_f16.wgsl@
scalarF16 :: T.Text
scalarF16 = $(embedStringFile "rts/wgsl/scalar_f16.wgsl")
{-# NOINLINE scalarF16 #-}

-- | The given atomic operations on storage buffers ('_global'), followed by
-- the same operations on workgroup memory ('_shared'). WGSL functions cannot
-- be polymorphic in the address space of a pointer, so the latter are copies
-- of the former with a different pointer type.
withSharedAtomics :: T.Text -> T.Text
withSharedAtomics global =
  global
    <> T.replace
      "ptr<storage, atomic<i32>, read_write>"
      "ptr<workgroup, atomic<i32>>"
      (T.replace "_global(" "_shared(" global)

-- | The atomic operations of @rts/wgsl/atomics.wgsl@, for both storage buffers
-- and workgroup memory.
atomics :: T.Text
atomics = withSharedAtomics atomicsGlobal

-- | The directives and support functions that precede all generated WGSL,
-- given the primitive types used by the kernels.  Support for f16 is only
-- included if it is used, as it requires a device with the @shader-f16@
-- feature.
wgslPrelude :: S.Set PrimType -> T.Text
wgslPrelude types =
  -- Put scalar32 in front of the other integer types since they are all
  -- internally represented using i32.
  mconcat $
    ["enable f16;\n" | f16]
      ++ [ "requires unrestricted_pointer_parameters;\n",
           scalar,
           scalar32,
           scalar8,
           scalar16,
           scalar64,
           atomics
         ]
      ++ concat [[scalarF16, withSharedAtomics atomicsF16Global] | f16]
  where
    f16 = FloatType Float16 `S.member` types

-- | @rts/wgsl/lmad_copy.wgsl@
lmadCopy :: T.Text
lmadCopy = $(embedStringFile "rts/wgsl/lmad_copy.wgsl")
{-# NOINLINE lmadCopy #-}

-- | @rts/wgsl/map_transpose.wgsl@
mapTranspose :: T.Text
mapTranspose = $(embedStringFile "rts/wgsl/map_transpose.wgsl")
{-# NOINLINE mapTranspose #-}

-- | @rts/wgsl/map_transpose_low_height.wgsl@
mapTransposeLowHeight :: T.Text
mapTransposeLowHeight = $(embedStringFile "rts/wgsl/map_transpose_low_height.wgsl")
{-# NOINLINE mapTransposeLowHeight #-}

-- | @rts/wgsl/map_transpose_low_width.wgsl@
mapTransposeLowWidth :: T.Text
mapTransposeLowWidth = $(embedStringFile "rts/wgsl/map_transpose_low_width.wgsl")
{-# NOINLINE mapTransposeLowWidth #-}

-- | @rts/wgsl/map_transpose_small.wgsl@
mapTransposeSmall :: T.Text
mapTransposeSmall = $(embedStringFile "rts/wgsl/map_transpose_small.wgsl")
{-# NOINLINE mapTransposeSmall #-}

-- | @rts/wgsl/map_transpose_large.wgsl@
mapTransposeLarge :: T.Text
mapTransposeLarge = $(embedStringFile "rts/wgsl/map_transpose_large.wgsl")
{-# NOINLINE mapTransposeLarge #-}
