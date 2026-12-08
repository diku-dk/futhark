entry add = map2 (f16.+)
entry sub = map2 (f16.-)
entry mul = map2 (f16.*)
entry div = map2 (f16./)
entry mod = map2 (f16.%)
entry pow = map2 (f16.**)

-- ==
-- entry: add
-- input  { [0.0f16, 1.0f16, 1.0f16, -1.0f16, 3.402823e38f16, 0f16,    0f16]
--          [0.0f16, 0.0f16, 0.0f16,  0.0f16, 10f16,          f16.nan, f16.inf] }
-- output { [0.0f16, 1.0f16, 1.0f16, -1.0f16, f16.inf,        f16.nan, f16.inf] }

-- ==
-- entry: sub
-- input  { [0.0f16, 0.0f16, 0.0f16, -3.402823e38f16]
--          [0.0f16, 1.0f16, -1.0f16, 10f16] }
-- output { [0.0f16, -1.0f16, 1.0f16, -f16.inf] }

-- ==
-- entry: mul
-- input  { [0.0f16, 0.0f16,  0.0f16,  1.0f16, 2.0f16]
--          [0.0f16, 1.0f16, -1.0f16, -1.0f16, 1.5f16] }
-- output { [0.0f16, 0.0f16, 0.0f16, -1.0f16, 3.0f16] }

-- ==
-- entry: div
-- input { [0.0f16, 0.0f16, 1.0f16, 2.0f16]
--         [1.0f16, -1.0f16, -1.0f16, 1.5f16] }
-- output { [0.0f16, 0.0f16, -1.0f16, 1.3333333333333f16] }

-- ==
-- entry: mod
-- input { [0.0f16,  0.0f16,  1.0f16, 2.0f16]
--         [1.0f16, -1.0f16, -1.0f16, 1.5f16] }
-- input { [-2.5f16, 2.5f16, 5.25f16, -0.75f16]
--         [2.0f16,  -2.0f16, -1.5f16, 0.5f16] }
-- output { [1.5f16, -1.5f16, -0.75f16, 0.25f16] }
-- no_webgpu input { [1.0f16, -1.0f16,  1.0f16]
--         [0.0f16,  f16.inf, f16.inf] }
-- output { [f16.nan, f16.inf, 1.0f16] }

-- ==
-- entry: pow
-- input  { [0.0f16,  1.0f16, 2.0f16,                2.0f16]
--          [1.0f16, -1.0f16, 1.5f16,                0f16] }
-- output { [0.0f16,  1.0f16, 2.8284271247461903f16, 1f16] }
-- no_webgpu input { [0f16, f16.nan, 1f16,     -2f16, -1f16]
--                   [0f16, 0f16,     f16.nan, 3f16,  f16.inf] }
-- output { [1f16, 1f16, 1f16, -8f16, 1f16] }

-- The remaining entries have a constant operand, which the simplifier
-- may fold.  Taking the reciprocal makes the sign of a zero visible.

entry add_zero = map (\(x: f16) -> 1 / (x + 0))
entry sub_neg_zero = map (\(x: f16) -> 1 / (x - -0))
entry zero_div = map (\(x: f16) -> 1 / (0 / x))
entry zero_pow = map (\(x: f16) -> 0 ** x)

-- WGSL implementations may ignore the sign of zero (WGSL spec,
-- "Differences from IEEE-754").
-- ==
-- entry: add_zero sub_neg_zero
-- no_webgpu input { [-0f16, 2f16] }
-- output { [f16.inf, 0.5f16] }

-- ==
-- entry: zero_div
-- no_webgpu input { [0f16, -0f16, f16.nan, -1f16, 2f16] }
-- output { [f16.nan, f16.nan, f16.nan, -f16.inf, f16.inf] }

-- ==
-- entry: zero_pow
-- no_webgpu input { [0f16, -0f16, f16.nan, -1f16, 2f16] }
-- output { [1f16, 1f16, f16.nan, f16.inf, 0f16] }
