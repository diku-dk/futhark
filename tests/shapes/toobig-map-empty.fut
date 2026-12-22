-- An empty array produced by a map must not have rows with more elements than
-- fit in an i64.
-- ==
-- input { 0i64 2i64 } output { empty([0][3][2]i32) }
-- input { 0i64 6148914691236517206i64 }
-- error: \[0\]\[3\]\[6148914691236517206\]

def main (n: i64) (m: i64) =
  map (\_ -> replicate 3 (replicate m 0i32)) (iota n)
