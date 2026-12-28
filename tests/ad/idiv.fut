-- Integer division by a constant whose square overflows.
-- ==
-- tags { autodiff }

-- ==
-- entry: fwd
-- input { 200000f32 65536i32 }
-- output { 0f32 }

entry fwd x k =
  jvp (\x -> f32.i32 (i32.f32 x / k)) x 1

-- ==
-- entry: rev
-- input { 200000f32 65536i32 }
-- output { 0f32 }

entry rev x k =
  vjp (\x -> f32.i32 (i32.f32 x / k)) x 1
