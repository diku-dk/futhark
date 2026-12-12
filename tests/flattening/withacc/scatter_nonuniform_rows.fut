-- Nonuniform scatter where the accumulator elements are rows.
-- ==
-- input { [2i64, 3i64, 1i64, 0i64]
--         [0i64, 2i64, -1i64, 1i64, 7i64]
--         [[1f32, 2f32], [3f32, 4f32], [5f32, 6f32], [7f32, 8f32], [9f32, 10f32]] }
-- output { [40f32, 72f32, 2f32, 0f32] }

def main (ns: []i64) (is: []i64) (vs: [][2]f32) =
  #[flattening(only_inner)]
  map (\n ->
         let r = scatter (replicate n (replicate 2 0f32)) is vs
         in f32.sum (map2 (*) (map f32.i64 (iota (n * 2))) (flatten r)))
      ns
