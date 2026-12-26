-- Failures that both servers must report and survive, the types they list, and
-- that 'clear' deletes the variables.

type s [n] = #a i32 | #b ([n]f32) | #c

entry main (x: i32) : i32 = x

entry f (n: i64) : [][](i32, bool) =
  tabulate_2d n 2 (\i j -> (i32.i64 (i + j), i == j))

entry mk_s (k: i32) : s [3] = if k == 0 then #a 7 else #b [1, 2, 3]

entry mk_ss (n: i64) : [](s [1]) = replicate n (#b [0])

entry use_ss (vs: [](s [1])) : i64 = length vs
