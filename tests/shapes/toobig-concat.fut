-- The result of a concatenation must not have more elements than fit
-- in an i64.
-- ==
-- input { 3i64 2i64 4i64 } output { 10i64 }
-- compiled input { 3074457345618258602i64 3074457345618258602i64 2i64 }
-- error: Concatenation

def main (n: i64) (m: i64) (k: i64) =
  let xs = flatten (tabulate_2d n k (\i j -> i + j) ++ tabulate_2d m k (\i j -> i * j))
  in xs[k * n - 1] + xs[length xs - 1] + xs[k + 1]
