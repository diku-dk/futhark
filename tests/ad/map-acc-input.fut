-- Reverse-mode AD of a map that takes an accumulator as input, where the
-- accumulator has been updated before the map.  This arises after fusion
-- (scatter_filter) and in nested vjp (vjp_vjp, scatter_free).
-- ==
-- tags { autodiff no_webgpu }
-- entry: scatter_filter
-- input { [1i64, 0i64, 2i64] [1f64, 3f64, 4f64] [5f64, 6f64, 7f64] }
-- output { [1f64, 2f64, 2f64] [0f64, 0f64, 0f64] }

-- ==
-- entry: vjp_vjp
-- input { [1f64, 2f64, 3f64] }
-- output { [6f64, 6f64, 6f64] }

-- ==
-- entry: scatter_free
-- input { [0.5f64, 2f64, 1f64, 1.5f64] [1f64, -0.5f64, 2f64, 0.25f64] }
-- output { [0f64, 5.5f64, 0f64, 0f64] }

def f [n] [m] (is: [n]i64) (xs: [n]f64, ws: [m]f64) : f64 =
  let r = scatter (copy ws) is xs
  in f64.sum r + f64.sum (filter (> 2) xs)

entry scatter_filter [n] [m] (is: [n]i64) (xs: [n]f64) (ws: [m]f64) =
  vjp (f is) (xs, ws) 1

def g (xs: []f64) = f64.sum (map (\x -> f64.sum (map (\y -> x * y) xs)) xs)

entry vjp_vjp (xs: []f64) = vjp (\xs -> f64.sum (vjp g xs 1)) xs 1

def h [n] (xs: [n]f64, ys: [n]f64) : f64 =
  f64.sum (map (\y -> let s = f64.maximum (scatter (copy xs) (indices xs) xs) in y * s * s) ys)

entry scatter_free [n] (xs: [n]f64) (ys: [n]f64) =
  vjp (\xs' -> f64.sum (vjp h (xs', ys) 1).0) xs 1
