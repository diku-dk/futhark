-- ==
-- tags { no_webgpu }
-- input {
--   [15i64, 0i64, 0i64, 0i64]
--   [[6i64, 0i64, 0i64, 0i64], [0i64, 0i64, 0i64, 0i64]]
-- } output {
--   [[3i64, 0i64, 0i64, 0i64], [15i64, 0i64, 0i64, 0i64]]
-- }

def step_rem (a: [4]i64) (b: [4]i64) : [4]i64 =
  loop r = replicate 4i64 0i64
  for t < 4i64 do
    let r0 = if t == 0i64 then copy a else r
    in if r0[0] >= b[0] then map2 (-) r0 b else r0

def gcd_while (n: [4]i64) (v: [4]i64) : [4]i64 =
  let (a, _) =
    loop (a, b) = (copy v, copy n)
    while b[0] != 0i64 do
      (b, step_rem a b)
  in a

entry main (n: [4]i64) (vs: [][4]i64) : [][4]i64 =
  #[flattening(only_outer)]
  map (gcd_while n) vs
