-- Two operators whose destinations are stored column-major, which a single
-- subhistogram must share in that layout. XXX: nothing here actually enforces
-- transposed storage; I believe it arises from flattening.
-- ==
-- input { [0i64] [1] [1,2] }
-- output { [24, 46] }

def main (is: []i64) (ys: []i32) (qs: []i32) =
  map (\x ->
         i32.sum (reduce_by_index (replicate 2 x) (+) 0 is ys)
         + i32.sum (reduce_by_index (replicate 2 (x * 10)) (+) 0 is ys))
      qs
