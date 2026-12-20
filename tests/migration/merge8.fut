-- An in-place update must not be moved before a GPUBody that reads an alias of
-- the updated array.
-- ==
-- input { true [[1,2,3],[4,5,6]] [0,0] }
-- output { [3, 3] [[1,42,3],[4,5,6]] }

def main (b: bool) (R: *[2][3]i32) (zs: []i32) =
  let xs = if b then R[0] else R[1]
  let y = xs[1] + 1
  let R[0,1] = 42
  in (map (+y) zs, R)
