-- Copying a strided slice into a reversed slice of the same array.
-- ==
-- input { [1,2,3,4,5,6] } output { [1,5,3,1,5,6] }

def main (a: *[]i32) = a with [3:0:-1] = copy a[0:6:2]
