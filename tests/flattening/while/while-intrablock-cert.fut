-- The element count check of c is hoisted out of the while loop, protected by
-- the loop's initial condition, which varies with the element of the outer map,
-- so we must use only the lifted certificates.
-- ==
-- input { [[1f32, 2f32], [3f32, 4f32]] 4f32 } output { [[1f32, 2f32], [28f32, 35f32]] }
-- structure gpu { Replicate 2 /SegMap/Assert 1 /Loop/SegMap/SegRed 2 }

def main [m] [n] (xss: [m][n]f32) (tol: f32) =
  #[flattening(no_outer)]
  #[flattening(no_intra)]
  map (\xs ->
         let (_, r, _) =
           loop (go, acc, c0) = (f32.sum xs > tol, xs, replicate n xs)
           while go do
             let c = map (\x -> map (\y -> x * y) acc) acc
             in ( false
                , #[flattening(only_intra)]
                  map2 (\r0 r1 -> f32.sum r0 + f32.sum r1) c c0
                , c
                )
         in r)
      xss
