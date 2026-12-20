-- Copying into a slice whose stride is negative at run time, overlapping the
-- source.
-- ==
-- input { [1,2,3,4,5,6] -1i64 } output { [1,4,3,2,1,6] }

def main (a: *[]i32) (s: i64) = a with [4:0:s] = (copy a[0:4] :> [4]i32)
