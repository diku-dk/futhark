-- Test with i8.*, which has no native atomic.
-- ==
-- input  {
--   4i64
--   [0, 1, 2, 1, 0, 3]
--   [1i8, -2i8, 3i8, 4i8, -5i8, 6i8]
-- }
-- output {
--   [-5i8, -8i8, 3i8, 6i8]
-- }
--
-- input  {
--   4i64
--   [0, 1, 2, 1, 0, 3, 2, 2]
--   [1i8, -2i8, 3i8, 4i8, -5i8, 6i8, 9i8, 10i8]
-- }
-- output {
--   [-5i8, -8i8, 14i8, 6i8]
-- }

def main [m] (n: i64) (is: [m]i32) (image: [m]i8) : [n]i8 =
  hist (*) 1 n (map i64.i32 is) image
