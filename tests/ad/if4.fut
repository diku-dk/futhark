-- Memory allocation for an if whose branches all return the same
-- array, which the multicore pipeline produces here.
-- ==
-- tags { autodiff no_webgpu }
-- input { [2i64, 0i64, 1i64] [1f64, 2f64, 3f64] [0.5f64, 2f64, 1f64] [1f64, 1f64] 0.25f64 }
-- output { [8f64, 0f64, 0f64] 0f64 }

def am [n] (is: [n]i64) (xs: [n]f64) (ys: [n]f64) (a: f64) =
  let (v, i) = reduce (\(v1, i1) (v2, i2) -> if v1 > v2 then (v1, i1) else (v2, i2)) (a, -1) (zip ys is)
  in if i < 0 then 0 else v * xs[i]

def f [n] [m] (is: [n]i64) (xs: [n]f64, ys: [n]f64, ws: [m]f64, a: f64) : (f64, [n]f64) =
  let v3 = map (\_ -> a * (am is xs ys a + am is xs ys a)) ws
  let v11 = if 1 > a then replicate n a else ys
  let v14 = map (\_ -> am is xs ys a) v11
  in (f64.sum v3, map2 (+) v11 v14)

entry main [n] [m] (is: [n]i64) (xs: [n]f64) (ys: [n]f64) (ws: [m]f64) (a: f64) =
  vjp (\(xs', a') -> (vjp (f is) (xs', ys, ws, a') (1, map2 (-) ys xs)).3) (xs, a) 1
