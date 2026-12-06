-- A size bound by a match pattern is hidden when it escapes the case, but can
-- be passed to size-polymorphic functions inside the case.
-- ==
-- input { 2i64 } output { 2i64 1i64 }

def main (n: i64) =
  let arr =
    match n
    case m -> iota m
  let s =
    match n
    case m -> i64.sum (iota m)
  in (length arr, s)
