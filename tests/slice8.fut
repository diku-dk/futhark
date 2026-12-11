-- A backwards slice must not start past the end of the array.
-- ==
-- entry: read
-- input { [1,2,3,4,5] 4i64 } output { [5,4,3,2,1] }
-- input { [1,2,3,4,5] 5i64 } error: out of bounds
-- input { empty([0]i32) 0i64 } error: out of bounds

-- ==
-- entry: update
-- input { [1,2,3,4,5] 4i64 } output { [4,3,2,1,0] }
-- input { [1,2,3,4,5] 5i64 } error: out of bounds

entry read (xs: []i32) (i: i64) = xs[i::-1]

entry update (xs: *[]i32) (i: i64) =
  let n = length xs[i::-1]
  in xs with [i::-1] = map i32.i64 (iota n)
