-- f32 test.  Does not test for infinity/NaN as we have no way of writing
-- that in Futhark yet.  Does test for overflow.

entry add = map2 (f32.+)
entry sub = map2 (f32.-)
entry mul = map2 (f32.*)
entry div = map2 (f32./)
entry mod = map2 (f32.%)
entry pow = map2 (f32.**)

-- ==
-- entry: add
-- input  { [0.0f32, 1.0f32, 1.0f32, -1.0f32, 3.402823e38f32, 0f32,    0f32]
--          [0.0f32, 0.0f32, 0.0f32,  0.0f32, 10f32,          f32.nan, f32.inf] }
-- output { [0.0f32, 1.0f32, 1.0f32, -1.0f32, 340282306073709652508363335590014353408.000000f32, f32.nan, f32.inf] }

-- ==
-- entry: sub
-- input  { [0.0f32, 0.0f32, 0.0f32, -3.402823e38f32]
--          [0.0f32, 1.0f32, -1.0f32, 10f32] }
-- output { [0.0f32, -1.0f32, 1.0f32, -340282306073709652508363335590014353408.000000f32] }

-- ==
-- entry: mul
-- input  { [0.0f32, 0.0f32,  0.0f32,  1.0f32, 2.0f32]
--          [0.0f32, 1.0f32, -1.0f32, -1.0f32, 1.5f32] }
-- output { [0.0f32, 0.0f32, 0.0f32, -1.0f32, 3.0f32] }

-- ==
-- entry: div
-- input { [0.0f32, 0.0f32, 1.0f32, 2.0f32]
--         [1.0f32, -1.0f32, -1.0f32, 1.5f32] }
-- output { [0.0f32, 0.0f32, -1.0f32, 1.3333333333333f32] }

-- ==
-- entry: mod
-- input { [0.0f32,  0.0f32,  1.0f32, 2.0f32]
--         [1.0f32, -1.0f32, -1.0f32, 1.5f32] }
-- output { [0.0f32, -0.0f32, -0.0f32, 0.5f32] }
-- input { [-2.5f32, 2.5f32, 5.25f32, -0.75f32]
--         [2.0f32,  -2.0f32, -1.5f32, 0.5f32] }
-- output { [1.5f32, -1.5f32, -0.75f32, 0.25f32] }
-- no_webgpu input { [1.0f32, -1.0f32,  1.0f32]
--         [0.0f32,  f32.inf, f32.inf] }
-- output { [f32.nan, f32.inf, 1.0f32] }

-- ==
-- entry: pow
-- input  { [0.0f32,  1.0f32, 2.0f32,                2.0f32]
--          [1.0f32, -1.0f32, 1.5f32,                0f32] }
-- output { [0.0f32,  1.0f32, 2.8284271247461903f32, 1f32] }
-- no_webgpu input { [0f32, f32.nan, 1f32,     -2f32, -0f32,  -1f32]
--                   [0f32, 0f32,     f32.nan, 3f32,  -1f32,  f32.inf] }
-- output { [1f32, 1f32, 1f32, -8f32, -f32.inf, 1f32] }

-- The remaining entries have a constant operand, which the simplifier
-- may fold.  Taking the reciprocal makes the sign of a zero visible.

entry add_zero = map (\(x: f32) -> 1 / (x + 0))
entry sub_neg_zero = map (\(x: f32) -> 1 / (x - -0))
entry zero_div = map (\(x: f32) -> 1 / (0 / x))
entry zero_pow = map (\(x: f32) -> 0 ** x)

-- ==
-- entry: add_zero sub_neg_zero
-- no_webgpu input { [-0f32, 2f32] }
-- output { [f32.inf, 0.5f32] }

-- ==
-- entry: zero_div
-- no_webgpu input { [0f32, -0f32, f32.nan, -1f32, 2f32] }
-- output { [f32.nan, f32.nan, f32.nan, -f32.inf, f32.inf] }

-- ==
-- entry: zero_pow
-- no_webgpu input { [0f32, -0f32, f32.nan, -1f32, 2f32] }
-- output { [1f32, 1f32, f32.nan, f32.inf, 0f32] }
