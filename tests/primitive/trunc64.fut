-- Rounding towards zero, also for values outside the range of i64.
-- ==
-- tags { no_webgpu no_metal }
-- input { [2.7f64, -2.7f64, 0f64, -0.5f64, 1e30f64, -1e20f64, -f64.inf, f64.inf, f64.nan] }
-- output { [2f64, -2f64, 0f64, -0f64, 1e30f64, -1e20f64, -f64.inf, f64.inf, f64.nan] }

def main = map f64.trunc
