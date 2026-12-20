-- An array produced by a map must not have more elements than fit in
-- an i64.
-- ==
-- input { 2i64 3i64 } output { 15i64 }
-- compiled input { 4294967296i64 4294967296i64 }
-- error: \[4294967296\]\[4294967296\]

def main (n: i64) (m: i64) =
  i64.sum (flatten (tabulate_2d n m (\i j -> i + j + 1)))
