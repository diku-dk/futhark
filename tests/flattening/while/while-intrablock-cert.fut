-- The element count check of c is hoisted out of the while loop, protected by
-- the loop's initial condition, which varies with the element of the outer map,
-- so we must use only the lifted certificates.
-- ==
-- input { [[1.0, 2.0], [3.0, 4.0]] 4.0 } output { [[1.0, 2.0], [28.0, 35.0]] }
-- structure gpu { Replicate 2 /SegMap/Assert 1 /Loop/SegMap/SegRed 2 }

def main [m] [n] (xss: [m][n]f64) (tol: f64) =
  #[flattening(no_outer)]
  #[flattening(no_intra)]
  map (\xs ->
         let (_, r, _) =
           loop (go, acc, c0) = (f64.sum xs > tol, xs, replicate n xs)
           while go do
             let c = map (\x -> map (\y -> x * y) acc) acc
             in ( false
                , #[flattening(only_intra)]
                  map2 (\r0 r1 -> f64.sum r0 + f64.sum r1) c c0
                , c
                )
         in r)
      xss
