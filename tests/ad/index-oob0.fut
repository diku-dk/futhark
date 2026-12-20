-- The derivative of an out-of-bounds index must fail, not write the adjoint
-- out of bounds.
-- ==
-- tags { autodiff }
-- input { [1f32,2f32,3f32] 1i64 } output { [0f32,2f32,0f32] }
-- input { [1f32,2f32,3f32] 5i64 } error: out of bounds

def main (xs: []f32) (i: i64) =
  vjp (\xs -> xs[i] * 2) xs 1
