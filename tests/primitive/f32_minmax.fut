-- ==
-- entry: testMax
-- input { [0f32, 1f32, -1f32, 1f32, f32.nan, -1f32, f32.nan, -1f32, -1f32 ]
--         [1f32, 1f32, 1f32, -1f32, -1f32, f32.nan, f32.nan, f32.inf, -f32.inf] }
-- output { [1f32, 1f32, 1f32, 1f32, -1f32, -1f32, f32.nan, f32.inf, -1f32] }

-- ==
-- entry: testMin
-- input { [0f32, 1f32, -1f32, 1f32, f32.nan, -1f32, f32.nan, -1f32, -1f32 ]
--         [1f32, 1f32, 1f32, -1f32, -1f32, f32.nan, f32.nan, f32.inf, -f32.inf] }
-- output { [0f32, 1f32, -1f32, -1f32, -1f32, -1f32, f32.nan, -1f32, -f32.inf] }

-- -0 is ordered below 0.  Compared as bits, since datasets cannot
-- distinguish -0f32 from 0f32.
-- ==
-- entry: testMaxBits
-- input { [0f32, -0f32] [-0f32, 0f32] }
-- output { [0x00000000u32, 0x00000000u32] }

-- ==
-- entry: testMinBits
-- input { [0f32, -0f32] [-0f32, 0f32] }
-- output { [0x80000000u32, 0x80000000u32] }

entry testMax = map2 f32.max
entry testMin = map2 f32.min
entry testMaxBits = map2 (\x y -> f32.to_bits (f32.max x y))
entry testMinBits = map2 (\x y -> f32.to_bits (f32.min x y))
