-- ==
-- tags { no_webgpu no_metal }
-- entry: testMax
-- input { [0f64, 1f64, -1f64, 1f64, f64.nan, -1f64, f64.nan, -1f64, -1f64 ]
--         [1f64, 1f64, 1f64, -1f64, -1f64, f64.nan, f64.nan, f64.inf, -f64.inf] }
-- output { [1f64, 1f64, 1f64, 1f64, -1f64, -1f64, f64.nan, f64.inf, -1f64] }

-- ==
-- entry: testMin
-- input { [0f64, 1f64, -1f64, 1f64, f64.nan, -1f64, f64.nan, -1f64, -1f64 ]
--         [1f64, 1f64, 1f64, -1f64, -1f64, f64.nan, f64.nan, f64.inf, -f64.inf] }
-- output { [0f64, 1f64, -1f64, -1f64, -1f64, -1f64, f64.nan, -1f64, -f64.inf] }

-- Negative zero is less than positive zero.
-- ==
-- entry: testSignedZeroes
-- input { [0f64, -0f64] [-0f64, 0f64] }
-- output { [0u64, 0u64] [0x8000000000000000u64, 0x8000000000000000u64] }

entry testMax = map2 f64.max
entry testMin = map2 f64.min
entry testSignedZeroes xs ys =
  ( map2 (\x y -> f64.to_bits (f64.max x y)) xs ys
  , map2 (\x y -> f64.to_bits (f64.min x y)) xs ys
  )
