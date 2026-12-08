-- Test unary operators for i8.

-- ==
-- entry: negatei8
-- input { [0i8, 1i8, -1i8, 8i8, -8i8] }
-- output { [0i8, -1i8, 1i8, -8i8, 8i8] }

-- ==
-- entry: absi8
-- input { [0i8, 1i8, -1i8, 8i8, -8i8, -128i8] }
-- output { [0i8, 1i8, 1i8, 8i8, 8i8, -128i8] }

-- The absolute value of the minimum value is the minimum value itself.
-- ==
-- entry: absnegativei8
-- input { [0i8, -1i8, -128i8] }
-- output { [false, false, true] }

-- ==
-- entry: sgni8
-- input { [0i8, 1i8, -1i8, 8i8, -8i8] }
-- output { [0i8, 1i8, -1i8, 1i8, -1i8] }

entry negatei8 = map (\x : i8 -> -x)
entry absi8 = map (i8.abs)
entry absnegativei8 = map (\x -> i8.abs x < 0)
entry sgni8 = map (i8.sgn)
