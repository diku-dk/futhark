-- Matching a tuple with more than ten components.
-- ==
-- input { 3 } output { 1 }
-- input { -3 } output { 0 }

type t = #a | #b

def f (p: (i32, i32, i32, i32, i32, i32, i32, i32, i32, i32, t)) =
  match p
  case (_, _, _, _, _, _, _, _, _, _, #a) -> 1i32
  case _ -> 0

def main (x: i32) = f (x, x, x, x, x, x, x, x, x, x, if x > 0 then #a else #b)
