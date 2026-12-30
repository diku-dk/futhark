-- Reverse-mode AD of a min/max histogram inside a map, whose values are free
-- in the map.
-- ==
-- tags { autodiff }
-- input { [0i64, 1i64, 0i64] [1f32, 5f32, 3f32] [2f32, 6f32] }
-- output { [0f32, 0f32, 3f32] [0f32, 3f32] }

def f [n] [m] (is: [n]i64, ys: [n]f32, ws: [m]f32) : f32 =
  f32.sum (map (\_ -> f32.sum (reduce_by_index (copy ws) f32.max (-f32.inf) is ys)) (iota n))

entry main [n] [m] (is: [n]i64) (ys: [n]f32) (ws: [m]f32) =
  let (_, ys_adj, ws_adj) = vjp f (is, ys, ws) 1
  in (ys_adj, ws_adj)
