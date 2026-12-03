def (&&&) f g = \x -> (f x, g x)

def wheel : ['z' + 1]i64 =
  replicate ('z' + 1) (-1) with ['r'] = 0

def part1 [n] (inp: [n]u8) = inp

def part2 [n] (inp: [n]u8) =
  let wheel = (copy wheel) with ['r'] = 6
  in map (\a -> wheel[i64.u8 a]) inp

entry main [n] (inp: [n]u8) =
  (part1 &&& part2) inp
