-- Some edge cases of literals that don't overflow, but are close
--
-- ==

entry main : (i8, i8, u16, f64) = (-128, 127, 65535, 1.79e308)

entry patterns (x: i8) (y: u8) : i32 =
  match (x, y)
  case (-128, 255) -> 0
  case (127, 0) -> 1
  case _ -> 2
