-- The derivative of an out-of-bounds index inside a map must fail, not write
-- the adjoint out of bounds.
-- ==
-- tags { autodiff no_webgpu }
-- input { [1f32,2f32,3f32] [0i64,2i64] } output { [2f32,0f32,2f32] }
-- input { [1f32,2f32,3f32] [0i64,5i64] } error: out of bounds

def main (xs: []f32) (is: []i64) =
  vjp (\xs -> map (\i -> xs[i] * 2) is) xs (map (const 1) is)
