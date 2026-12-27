-- The vjp of the partition produces a scanomap whose post lambda consumes a
-- map result that aliases a row of an input array.
-- ==
-- tags { autodiff no_webgpu }

def f (xs: []f64, a: f64) =
  let ys = loop acc = xs while acc[0] < 1 do map (* a) acc
  let (_, zs) = partition (\_ -> f64.sum (filter (> 1) ys) > 2) xs
  in f64.sum zs

-- ==
-- entry: top
-- input { [0.5f64, 0.25f64, 0.1f64] 2f64 } output { [1f64, 1f64, 1f64] 0f64 }
entry top (xs: []f64) (a: f64) = vjp f (xs, a) 1

-- ==
-- entry: in_map
-- input { [0.5f64, 0.25f64, 0.1f64] 2f64 }
-- output { [[1f64, 1f64, 1f64], [1f64, 1f64, 1f64]] [0f64, 0f64] }
entry in_map (xs: []f64) (a: f64) =
  map (\s -> vjp f (map (* s) xs, a) 1) [1, 0.5] |> unzip
