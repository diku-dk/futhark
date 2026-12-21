-- The derivative creates an accumulator in each iteration of the map, which is
-- updated in an irregular inner loop. Only the iteration that creates it can
-- update it.
-- ==
-- tags { autodiff }
-- input { 37i64 3i64 } output { [-215f32, -251f32, -287f32] }

def f [n] (x: [n]f32) : [n]f32 =
  map (\i -> f32.sum (map (\j -> x[j] * x[i]) (iota (i % 4)))) (iota n)

def main (n: i64) (k: i64) =
  let x = map (\i -> f32.i64 (i % 7) - 3) (iota n)
  let dys = map (\r -> map (\i -> f32.i64 ((i + r) % 5)) (iota n)) (iota k)
  in map f32.sum (mjp f x dys)
