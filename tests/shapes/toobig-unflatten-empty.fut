-- An empty array produced by unflatten must not have rows with more elements
-- than fit in an i64.
-- ==
-- input { 2i64 empty([0]i32) } output { empty([0][3][2]i32) }
-- input { 6148914691236517206i64 empty([0]i32) }
-- error: \[0\]\[3\]\[6148914691236517206\]

def main (m: i64) (xs: []i32) =
  let n = length xs
  in unflatten_3d (xs :> [n * 3 * m]i32)
