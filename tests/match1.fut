-- After inlining, the first case always matches, but the second case
-- still comes before it.
-- ==
-- input { 1i32 } output { 1i32 }

def f (a: i32) (y: i32) = match (a, y) case (5, _) -> 1i32 case (_, 1) -> 2 case _ -> 3

def main (y: i32) = f 5 y
