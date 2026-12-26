-- Loops whose initial value already has an adjoint during the return sweep.
-- This can be due to a later use of the same array, or, for an array free in a
-- map.
-- ==
-- tags { autodiff no_webgpu }

def later_use (ys: []f32) =
  let r = loop acc = ys for _i < 2 do map (* 2) acc
  in f32.sum (map2 (*) r ys)

-- ==
-- entry: later_use_jvp later_use_vjp
-- input { [1f32, 2f32, 3f32] }
-- output { [8f32, 16f32, 24f32] }

entry later_use_jvp [n] (ys: [n]f32) =
  tabulate n (\i -> jvp later_use ys (replicate n 0 with [i] = 1))

entry later_use_vjp (ys: []f32) = vjp later_use ys 1

def free_in_map [n] (xs: [n]f32) (ys: [n]f32) : [n]f32 =
  map (\p -> (loop acc = ys for _i < 2 do map (* p) acc)[0]) xs

-- ==
-- entry: free_in_map_jvp free_in_map_vjp
-- input { [1f32, 2f32, 3f32] [4f32, 5f32, 6f32] }
-- output { [36f32, 0f32, 0f32] }

entry free_in_map_jvp [n] (xs: [n]f32) (ys: [n]f32) =
  tabulate n (\i -> f32.sum (map2 (*) xs (jvp (free_in_map xs) ys (replicate n 0 with [i] = 1))))

entry free_in_map_vjp [n] (xs: [n]f32) (ys: [n]f32) = vjp (free_in_map xs) ys xs
