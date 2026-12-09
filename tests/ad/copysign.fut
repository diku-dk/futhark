-- The derivative of copysign with respect to its first argument
-- depends on the signs of both arguments, including the sign of zero.
-- ==
-- tags { autodiff }
-- entry: fwd rev
-- input { [-2.5f64, -1f64, -0.5f64, 2f64] [1.5f64, -1.5f64, 0f64, -0f64] }
-- output { [-1f64, 1f64, -1f64, -1f64] }

entry fwd = map2 (\x y -> jvp (\x -> f64.copysign x y) x 1)
entry rev = map2 (\x y -> vjp (\x -> f64.copysign x y) x 1)
