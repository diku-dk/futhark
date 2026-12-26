-- The map reads acc, so the reduction it adds to acc must not be put in the
-- memory of acc, even though the map's own result is.
-- ==
-- input { [10i32, 20i32, 30i32, 40i32] [[1i32, 2i32], [3i32, 4i32], [5i32, 6i32], [7i32, 8i32]] 2i64 }
-- output { [13i32, 27i32, 30i32, 40i32] }

def main [n] [m] (acc: *[n]i32) (xss: [n][m]i32) (k: i64) =
  acc with [:k] = map2 (+) acc[:k] (map i32.sum xss[:k])
