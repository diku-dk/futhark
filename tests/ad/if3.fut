-- After full flattening, the reverse sweep of the inner if is a
-- thread-invariant if in a segmap, whose branches both return the adjoint
-- accumulator of ws unchanged, one of them with the index certificates of
-- ws[1 % m].  This crashed the simplifier in the GPU pipeline.
-- ==
-- tags { autodiff no_webgpu }
-- input { [[1f64, 2f64], [3f64, 4f64]] [1f64, 2f64] 2f64 }
-- output { [[0f64, 0f64], [0f64, 0f64]] [4f64, 4f64] 6f64 }

def f [n] [m] (zss: [n][m]f64, ws: [m]f64, a: f64) : f64 =
  let v =
    map (\r ->
           (loop (go, k, acc) = (true, 0i32, ws)
            while go do
              ( k < 2 && (if f64.sum acc - r[0] > a then f64.product ws else (if m == 0 then 0.5 else ws[1 % m])) > 1
              , k + 1
              , map (* a) ws
              )).2)
        zss
  in f64.sum (flatten v)

entry main [n] [m] (zss: [n][m]f64) (ws: [m]f64) (a: f64) =
  vjp f (zss, ws, a) 1
