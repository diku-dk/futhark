-- The derivative of copysign with respect to its first argument
-- depends on the signs of both arguments, including the sign of zero.
-- ==
-- tags { autodiff no_webgpu }
-- entry: fwd rev
-- input { [-2.5f32, -1f32, -0.5f32, 2f32] [1.5f32, -1.5f32, 0f32, -0f32] }
-- output { [-1f32, 1f32, -1f32, -1f32] }

entry fwd = map2 (\x y -> jvp (\x -> f32.copysign x y) x 1)
entry rev = map2 (\x y -> vjp (\x -> f32.copysign x y) x 1)
