-- A zero adjoint must contribute nothing, even where a partial derivative is
-- infinite.  In each entry, a value is used only in a comparison, so its
-- adjoint is zero, but its partial derivative with respect to x is y = inf.

-- ==
-- tags { autodiff }

-- ==
-- entry: binop
-- input { 2f32 f32.inf }
-- output { 0f32 1f32 }

entry binop (x: f32) (y: f32) =
  vjp (\(x, y) -> let p = x * y in if p > 0 then y else 0) (x, y) 1

-- ==
-- entry: map_result
-- input { [1f32, 2f32] f32.inf }
-- output { [1f32, 1f32] 0f32 }

entry map_result (xs: []f32) (y: f32) =
  vjp (\(xs, y) ->
         let (as, bs) = unzip (map (\x -> (x * y, x + 1)) xs)
         in if as[0] > 0 then f32.sum bs else 0)
      (xs, y)
      1
