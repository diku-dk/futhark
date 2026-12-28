-- The prelude computes 'b' in every thread, because it consumes a
-- copy of 'ws', so the tiled loop must read 'b' from the prelude.
-- ==
-- tags { no_webgpu }
-- input { [[1f64, 2f64], [3f64, 4f64]] [1f64, 2f64] 2f64 }
-- output { [31f64, 69f64] }
-- structure gpu { SegMap/Loop/Loop/SegMap 2 }

def main (zss: [][]f64) (ws: []f64) (a: f64) =
  #[flattening(only_outer)]
  map (\r ->
         let b = loop b = copy ws for i < length ws do b with [i] = a * b[i]
         in loop acc = r[0]
            for i < length ws do
              acc + f64.sum (map2 (\x y -> x * y * b[i]) r ws))
      zss
