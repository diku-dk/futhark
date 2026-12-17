-- f64 test.  Does not test for infinity/NaN as we have no way of writing
-- that in Futhark yet.  Does test for overflow.

entry add = map2 (f64.+)
entry sub = map2 (f64.-)
entry mul = map2 (f64.*)
entry div = map2 (f64./)
entry mod = map2 (f64.%)
entry pow = map2 (f64.**)

-- ==
-- tags { no_webgpu no_metal }
-- entry: add
-- input  { [0.0f64, 1.0f64, 1.0f64, -1.0f64, 1.79769e308, 0f64,    0f64]
--          [0.0f64, 0.0f64, 0.0f64,  0.0f64, 10f64,       f64.nan, f64.inf] }
-- output { [0.0f64, 1.0f64, 1.0f64, -1.0f64, 1.79769e308, f64.nan, f64.inf] }

-- ==
-- entry: sub
-- input  { [0.0f64, 0.0f64, 0.0f64, -1.79769e308]
--          [0.0f64, 1.0f64, -1.0f64, 10f64] }
-- output { [0.0f64, -1.0f64, 1.0f64, -1.79769e308] }

-- ==
-- entry: mul
-- input  { [0.0f64, 0.0f64,  0.0f64,  1.0f64, 2.0f64]
--          [0.0f64, 1.0f64, -1.0f64, -1.0f64, 1.5f64] }
-- output { [0.0f64, 0.0f64, 0.0f64, -1.0f64, 3.0f64] }

-- ==
-- entry: div
-- input { [0.0f64, 0.0f64, 1.0f64, 2.0f64]
--         [1.0f64, -1.0f64, -1.0f64, 1.5f64] }
-- output { [0.0f64, 0.0f64, -1.0f64, 1.3333333333333f64] }

-- ==
-- entry: mod
-- input { [0.0f64,  0.0f64,  1.0f64, 2.0f64]
--         [1.0f64, -1.0f64, -1.0f64, 1.5f64] }
-- input { [-2.5f64, 2.5f64, 5.25f64, -0.75f64]
--         [2.0f64,  -2.0f64, -1.5f64, 0.5f64] }
-- output { [1.5f64, -1.5f64, -0.75f64, 0.25f64] }
-- input { [1.0f64, -1.0f64,  1.0f64]
--         [0.0f64,  f64.inf, f64.inf] }
-- output { [f64.nan, f64.inf, 1.0f64] }

-- ==
-- entry: pow
-- input  { [0.0f64,  1.0f64, 2.0f64,                2.0f64, 10.0f64]
--          [1.0f64, -1.0f64, 1.5f64,                0f64,   300.0f64] }
-- output { [0.0f64,  1.0f64, 2.8284271247461903f64, 1f64,   1e300f64] }
-- input { [0f64, f64.nan, 1f64,     -2f64, -0f64,  -1f64]
--         [0f64, 0f64,     f64.nan, 3f64,  -1f64,  f64.inf] }
-- output { [1f64, 1f64, 1f64, -8f64, -f64.inf, 1f64] }

-- The remaining entries have a constant operand, which the simplifier
-- may fold.  Taking the reciprocal makes the sign of a zero visible.

entry add_zero = map (\(x: f64) -> 1 / (x + 0))
entry sub_neg_zero = map (\(x: f64) -> 1 / (x - -0))
entry zero_div = map (\(x: f64) -> 1 / (0 / x))
entry zero_pow = map (\(x: f64) -> 0 ** x)

-- ==
-- entry: add_zero sub_neg_zero
-- input { [-0f64, 2f64] }
-- output { [f64.inf, 0.5f64] }

-- ==
-- entry: zero_div
-- input { [0f64, -0f64, f64.nan, -1f64, 2f64] }
-- output { [f64.nan, f64.nan, f64.nan, -f64.inf, f64.inf] }

-- ==
-- entry: zero_pow
-- input { [0f64, -0f64, f64.nan, -1f64, 2f64] }
-- output { [1f64, 1f64, f64.nan, f64.inf, 0f64] }
