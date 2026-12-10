-- A tuple pattern with more than ten components, one of which is not a
-- variable.
-- ==
-- input { 3 }
-- output { 7 }

def f (p: (i32, i32, i32, i32, i32, i32, i32, i32, i32, i32, (i32, i32))) =
  let (_, _, _, _, _, _, _, _, _, _, (a, b)) = p
  in a + b

def main (x: i32) = f (x, x, x, x, x, x, x, x, x, x, (x, x + 1))
