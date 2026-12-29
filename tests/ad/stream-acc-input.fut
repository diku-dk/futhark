-- Forward-mode AD of a Stream that has an accumulator input.  Fusion puts
-- the scatter into the Stream.
-- ==
-- tags { autodiff }
-- entry: fwd fwd_vec
-- input { [1.25f32, 1f32, 1f32] }
-- output { [6f32, 4f32, 2f32] }

def f [m] (ws: [m]f32) : f32 =
  let v = scan (+) 0 ws
  let w = scatter (copy ws) (map (\x -> i64.f32 x % m) v) v
  in f32.sum v + f32.sum w

entry fwd [m] (ws: [m]f32) =
  tabulate m (\i -> jvp f ws (replicate m 0 with [i] = 1))

entry fwd_vec [m] (ws: [m]f32) =
  jmp f ws (tabulate m (\i -> replicate m 0 with [i] = 1))
