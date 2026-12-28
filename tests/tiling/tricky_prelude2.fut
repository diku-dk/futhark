-- A prelude statement that is not used by the tiled reduction must
-- not be moved past a statement that consumes an array it observes,
-- here through the slice 't'.
-- ==
-- tags { no_webgpu }
-- input { [0i64, 2i64, 5i64] [1f64, 2f64, 3f64] [1f64, 2f64] }
-- output { [16f64, 25f64] }
-- structure gpu { SegMap/Loop/SegMap 2 }

def main (is: []i64) (xs: []f64) (ss: []f64) =
  #[flattening(only_outer)]
  map (\s ->
         let r = map (* s) xs
         let t = r[1:]
         let x0 = f64.sum t
         let v = scatter r is xs
         in x0 + f64.sum (map2 (*) v xs))
      ss
