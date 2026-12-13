-- Nonuniform reduce_by_index where the accumulator elements are rows, sharing
-- an accumulator with a scalar array.  The rows may be empty.
-- ==
-- tags { no_webgpu }
-- input { 2i64
--         [2i64, 3i64, 1i64, 0i64]
--         [0i64, 2i64, -1i64, 1i64, 0i64, 7i64]
--         [[1f32, 2f32], [3f32, 4f32], [5f32, 6f32], [7f32, 8f32], [9f32, 10f32], [11f32, 12f32]]
--         [1i32, 2i32, 3i32, 4i32, 5i32, 6i32] }
-- output { [54f32, 90f32, 12f32, 0f32] }
-- input { 0i64
--         [2i64, 3i64, 1i64, 0i64]
--         [0i64, 2i64, -1i64, 1i64, 0i64, 7i64]
--         empty([6][0]f32)
--         [1i32, 2i32, 3i32, 4i32, 5i32, 6i32] }
-- output { [4f32, 8f32, 0f32, 0f32] }

def main (k: i64) (ns: []i64) (is: []i64) (vs: [][k]f32) (ws: []i32) =
  #[flattening(only_inner)]
  map (\n ->
         let (r, q) =
           unzip (reduce_by_index (zip (replicate n (replicate k 0f32)) (replicate n 0i32))
                                  (\(a, b) (c, d) -> (map2 (+) a c, b + d))
                                  (replicate k 0, 0)
                                  is
                                  (zip vs ws))
         in f32.sum (map2 (*) (map f32.i64 (iota (n * k))) (flatten r))
            + f32.i32 (i32.sum (map2 (*) (map i32.i64 (iota n)) q)))
      ns
