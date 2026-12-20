-- Copying a reversed slice into an overlapping part of the same array.  The
-- source must not be short-circuited, as it covers elements 1..4.
-- ==
-- input { [1,2,3,4,5,6] } output { [5,4,3,2,5,6] }

def main (a: *[]i32) = a with [0:4] = copy a[4:0:-1]
