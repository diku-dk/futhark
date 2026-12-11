-- ==
-- entry: testMax
-- input { [0f16, 1f16, -1f16, 1f16, f16.nan, -1f16, f16.nan, -1f16, -1f16 ]
--         [1f16, 1f16, 1f16, -1f16, -1f16, f16.nan, f16.nan, f16.inf, -f16.inf] }
-- output { [1f16, 1f16, 1f16, 1f16, -1f16, -1f16, f16.nan, f16.inf, -1f16] }

-- ==
-- entry: testMin
-- input { [0f16, 1f16, -1f16, 1f16, f16.nan, -1f16, f16.nan, -1f16, -1f16 ]
--         [1f16, 1f16, 1f16, -1f16, -1f16, f16.nan, f16.nan, f16.inf, -f16.inf] }
-- output { [0f16, 1f16, -1f16, -1f16, -1f16, -1f16, f16.nan, -1f16, -f16.inf] }

-- -0 is ordered below 0.  Compared as bits, since datasets cannot
-- distinguish -0f16 from 0f16.
-- ==
-- entry: testMaxBits
-- input { [0f16, -0f16] [-0f16, 0f16] }
-- output { [0x0000u16, 0x0000u16] }

-- ==
-- entry: testMinBits
-- input { [0f16, -0f16] [-0f16, 0f16] }
-- output { [0x8000u16, 0x8000u16] }

entry testMax = map2 f16.max
entry testMin = map2 f16.min
entry testMaxBits = map2 (\x y -> f16.to_bits (f16.max x y))
entry testMinBits = map2 (\x y -> f16.to_bits (f16.min x y))
