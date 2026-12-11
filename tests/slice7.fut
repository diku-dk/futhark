-- With a negative stride, an elided start defaults to n-1 and an elided
-- end to -1, also when the other bound is given.
-- ==
-- entry: main
-- input { [1,2,3,4,5] 4i64 0i64 -1i64 }
-- output { [5,4,3,2,1] [5,4,3,2] }

-- ==
-- entry: update
-- input { [1,2,3,4,5] }
-- output { [9,9,9,9,5] }

entry main (xs: []i32) (i: i64) (j: i64) (k: i64) =
  (xs[i::k], xs[:j:k])

entry update (xs: *[]i32) =
  xs with [3::-1] = [9,9,9,9]
