-- An update path in which a slice is followed by another step.
-- ==
-- input { [1,2,3,4,5] 1i64 } output { [1,2,9,4,5] }
-- input { [1,2,3,4,5] 2i64 } error: out of bounds|Bad update

def main (xs: *[5]i32) (i: i64) = xs with [1:3][i] = 9
