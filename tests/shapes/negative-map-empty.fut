-- An empty array produced by a map must not have negative dimensions.
-- ==
-- input { 0i64 2i64 } output { empty([0][2]i32) }
-- input { 0i64 -1i64 }
-- error: \[0\]\[-1\]

def main (n: i64) (m: i64) =
  map (\_ -> replicate m 0i32) (iota n)
