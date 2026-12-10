-- Rounding towards zero, also for values outside the range of i32.
-- ==
-- input { [2.7f32, -2.7f32, 0f32, -0.5f32, 3e9f32, -1e20f32, -f32.inf, f32.inf, f32.nan] }
-- output { [2f32, -2f32, 0f32, -0f32, 3e9f32, -1e20f32, -f32.inf, f32.inf, f32.nan] }

def main = map f32.trunc
