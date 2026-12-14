-- Indexing an array literal must not be simplified to an element that aliases
-- an array that is consumed later.
-- ==
-- input { true [[1i64, 2i64, 3i64], [4i64, 5i64, 6i64]] }
-- output { [[0i64, 1i64, 2i64], [4i64, 5i64, 6i64]] }
-- input { false [[1i64, 2i64, 3i64], [4i64, 5i64, 6i64]] }
-- output { [[4i64, 5i64, 6i64], [4i64, 5i64, 6i64]] }

def main b (xs: *[2][3]i64) =
  let v = if b then iota 3 else ([xs[1]])[0]
  in xs with [0] = v
