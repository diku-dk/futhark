-- The size of a dead array must not be assumed non-negative, because
-- the check that would fail for a negative size is removed along with
-- the array.
-- ==
-- input { [1i32, 2i32, 3i32] -1i64 }
-- error: .*

entry main (arr: []i32) (n: i64) =
  let xs = iota n
  in (arr[n], length xs)
