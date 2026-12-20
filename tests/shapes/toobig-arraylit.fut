-- An array literal must not have more elements than fit in an i64.
-- ==
-- input { 3i64 } output { 3i64 }
-- compiled input { 4611686018427387904i64 }
-- error: \[2\]\[4611686018427387904\]

def main (n: i64) =
  let xs = flatten [iota n, iota n]
  in xs[length xs - 1] + xs[1]
