-- Test with i16.*, which has no native atomic.
-- ==
-- input  {
--   4i64
--   [0, 1, 1, 0]
--   [1i16, -2i16, 4i16, -5i16]
-- }
-- output {
--   [-5i16, -8i16, 1i16, 1i16]
-- }

def main [m] (n: i64) (is: [m]i32) (image: [m]i16) : [n]i16 =
  hist (*) 1 n (map i64.i32 is) image
