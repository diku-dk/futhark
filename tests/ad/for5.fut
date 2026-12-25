-- Loops whose initial value already has an adjoint during the return sweep.
-- This can be due to a later use of the same array, or, for an array free in a
-- map.
-- ==
-- tags { autodiff }

def later_use (ys: []f64) =
  let r = loop acc = ys for _i < 2 do map (* 2) acc
  in f64.sum (map2 (*) r ys)

-- ==
-- entry: later_use_jvp later_use_vjp
-- input { [1.0, 2.0, 3.0] }
-- output { [8.0, 16.0, 24.0] }

entry later_use_jvp [n] (ys: [n]f64) =
  tabulate n (\i -> jvp later_use ys (replicate n 0 with [i] = 1))

entry later_use_vjp (ys: []f64) = vjp later_use ys 1

def free_in_map [n] (xs: [n]f64) (ys: [n]f64) : [n]f64 =
  map (\p -> (loop acc = ys for _i < 2 do map (* p) acc)[0]) xs

-- ==
-- entry: free_in_map_jvp free_in_map_vjp
-- input { [1.0, 2.0, 3.0] [4.0, 5.0, 6.0] }
-- output { [36.0, 0.0, 0.0] }

entry free_in_map_jvp [n] (xs: [n]f64) (ys: [n]f64) =
  tabulate n (\i -> f64.sum (map2 (*) xs (jvp (free_in_map xs) ys (replicate n 0 with [i] = 1))))

entry free_in_map_vjp [n] (xs: [n]f64) (ys: [n]f64) = vjp (free_in_map xs) ys xs
