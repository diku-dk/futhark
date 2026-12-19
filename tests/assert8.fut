-- Keep assertion even though this loop parameter is unused.
-- ==
-- input { 5i64 1 }
-- error: p < 3

def main (n: i64) (x: i32) =
  let (_, y) = loop (p, acc) = (0i64, x) for _i < n do (p + 1, assert (p < 3) (acc * 3 + 1))
  in y
