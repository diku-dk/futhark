-- An update path with a field step after a slice, in an array of records whose
-- field is an array.
-- ==
-- input { [[1,2,3],[4,5,6],[7,8,9],[10,11,12]] [1,2,3,4] 1i64 2i64 }
-- output { [[1,2,3],[4,5,6],[7,8,5],[10,11,12]] [1,2,3,4] }
-- input { [[1,2,3],[4,5,6],[7,8,9],[10,11,12]] [1,2,3,4] 2i64 0i64 }
-- error: out of bounds|Bad update

def main (as: [4][3]i32) (bs: [4]i32) (i: i64) (j: i64) =
  let rs = map2 (\a b -> {a, b}) as bs
  let rs' = rs with [1:3][i].a[j] = 5
  in (map (.a) rs', map (.b) rs')
