-- Assertions must not be lost when map results that are merely parameters or
-- free variables are simplified away.
-- ==
-- tags { no_webgpu }
-- entry: lifted_param lifted_free other_result interchanged_loop
-- input { [1i64, 2i64] 3i64 }
-- error: > 50

entry lifted_param [n] (xs: [n]i64) (k: i64) =
  map (\x -> assert (k > 50) x) (opaque xs)

entry lifted_free [n] (xs: [n]i64) (k: i64) =
  map (\_ -> assert (k > 50) k) xs

entry other_result [n] (xs: [n]i64) (k: i64) =
  let ys = opaque (map (+ k) xs)
  in unzip (map2 (\x y -> (assert (x > 50) y, x)) xs ys)

entry interchanged_loop [n] (xs: [n]i64) (_: i64) =
  #[flattening(only_full)]
  map (\x ->
         let (a, b) =
           loop (a, b) = (x, x + 7)
           for i < 3 do
             let z = i64.sum (opaque (iota (x + i)))
             in (assert (z > 50) b, a)
         in a * 2 + b)
      xs
