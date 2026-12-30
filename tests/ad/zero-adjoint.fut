-- A zero adjoint must contribute nothing, even where a partial derivative is
-- infinite.  In each entry, a value is used only in a comparison, so its
-- adjoint is zero, but one of its partial derivatives is infinite.

-- ==
-- tags { autodiff no_webgpu }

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

-- ==
-- entry: mul_reduce
-- input { [2f32, f32.inf] }
-- output { [1f32, 0f32] }

entry mul_reduce (xs: []f32) =
  vjp (\xs -> if f32.product xs > 0 then xs[0] else 0) xs 1

-- ==
-- entry: mul_hist
-- input { [2f32, f32.inf] }
-- output { [1f32, 0f32] }

entry mul_hist (xs: []f32) =
  vjp (\xs -> if (hist (*) 1 1 (map (const 0) xs) xs)[0] > 0 then xs[0] else 0) xs 1
