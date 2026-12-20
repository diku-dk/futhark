-- The length of a concatenation must fit in an i64.
-- ==
-- input { 3i64 2i64 } output { 1i64 }
-- compiled input { 9223372036854775807i64 1i64 }
-- error: Concatenation

def main (n: i64) (m: i64) =
  let xs = iota n ++ iota m
  in xs[length xs - 1] + xs[3]
