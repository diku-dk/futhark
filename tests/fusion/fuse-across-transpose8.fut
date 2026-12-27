-- Fusion composes permutations of different lengths when it fuses the maps
-- that vector-mode AD produces for these histograms.
-- ==
-- tags { autodiff no_webgpu }
-- input { [0i64, 2i64, 0i64] [1f32, 2f32, 3f32] [0.5f32, 2f32, 1.5f32] 0f32 }
-- output { [[1f32, 2f32, 3f32], [1f32, 2f32, 3f32]]
--          [[1f32, 1f32, 2f32], [0.5f32, 0.5f32, 1f32]]
--          [1f32, 0.5f32] }

def f [n] (is: [n]i64) (xs: [n]f32, ws: []f32, a: f32) : (f32, [n]f32) =
  let v3 = hist f32.max a 3 is ws
  let v6 = hist (+) 0 5 (map (\p -> i64.f32 (f32.abs p * 3)) ws) ws
  in (f32.sum v3 + f32.sum v6, xs)

entry main [n] (is: [n]i64) (xs: [n]f32) ws a =
  mjp (f is) (xs, ws, a) [(1, xs), (0.5, xs)] |> unzip3
