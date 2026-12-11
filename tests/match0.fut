-- Cases after one that always matches are unreachable.
-- ==
-- input { 5i32 } output { 1i32 }

def main (x: i32) = match x case _ -> 1i32 case 5 -> 2 case _ -> 3
