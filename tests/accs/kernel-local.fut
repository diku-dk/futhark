-- A kernel indexing the result of a with_acc bound inside the same kernel.
-- ==
-- tags { no_webgpu }
-- input { [[1f32, 2f32], [3f32, 4f32], [5f32, 6f32]] }
-- output { [25f32, 50f32] }

import "intrinsics"

def cols [n] [m] (xs: [n][m]f32) (s: f32) =
  let ys = scatter_stream (map (map (* s)) xs) (\(acc: *acc ([n][m]f32)) (i, r) -> write acc i r) [(0, map (* s) xs[1])]
  in f32.sum (map (\j -> f32.sum (map (\r -> r[j]) ys)) (iota m))

entry main [n] [m] (xs: [n][m]f32) =
  map (cols xs) [1, 2]
