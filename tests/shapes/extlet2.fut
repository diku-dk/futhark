-- The existential size must be bound even when the expression is an argument
-- and its size is used afterwards.
-- ==
-- entry: let_pat let_with let_fun
-- input { 3 } output { [1i64, 2i64, 1i64, 2i64] }

def tail' [n] (xs: [n]i64) : [n - 1]i64 = xs[1:]

entry let_pat (s: i32) =
  let ys = tail' (let l = s in iota (i64.i32 l))
  in ys ++ ys

entry let_with (s: i32) =
  let ys = tail' (let l = [s] let l[0] = s in iota (i64.i32 l[0]))
  in ys ++ ys

entry let_fun (s: i32) =
  let ys = tail' (let g (x: i32) = x in iota (i64.i32 (g s)))
  in ys ++ ys
