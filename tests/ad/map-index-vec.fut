-- The inner map indexes x and its tangents, and the simplifier hoists those
-- indexes out of it, protected by a branch on the map being nonempty.
-- ==
-- tags { autodiff no_webgpu }
-- input { 1500i64 2i64 } output { [-10513.0, -10525.0] }

def f [n] (x: [n]f64) : [n]f64 =
  map (\i -> f64.sum (map (\j -> x[j] * x[i]) (iota (i % 4)))) (iota n)

entry main (n: i64) (k: i64) =
  let x = map (\i -> f64.i64 (i % 7) - 3) (iota n)
  let dxs = map (\r -> map (\i -> f64.i64 ((i + r) % 5)) (iota n)) (iota k)
  in map f64.sum (jmp f x dxs)
