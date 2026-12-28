-- Unsigned integers in differentiated functions, and in the results of
-- differentiation.
-- ==
-- tags { autodiff }

-- ==
-- entry: division
-- input { 4000000000u32 } output { 1333333333u32 }

-- ==
-- entry: comparison
-- input { 4000000000u32 1f32 } output { 0u32 2f32 }

-- ==
-- entry: result
-- input { 3f32 } output { 9f32 4u32 }

entry division (x: u32) = (jvp2 (\x -> x / 3) x 1).0

entry comparison (x: u32) (a: f32) =
  vjp (\(x, a) -> if x > 5 then a * 2 else a * 3) (x, a) 1

entry result (x: f32) =
  let (r, k) = (jvp2 (\x -> (x * x, u32.f32 x)) x 1).0
  in (r, k + 1)
