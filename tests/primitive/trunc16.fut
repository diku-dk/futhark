-- Rounding towards zero, also for values outside the range of i16.
-- ==
-- input { [2.7f16, -2.7f16, 0f16, -0.5f16, 40000f16, -40000f16, -f16.inf, f16.inf, f16.nan] }
-- output { [2f16, -2f16, 0f16, -0f16, 40000f16, -40000f16, -f16.inf, f16.inf, f16.nan] }

def main = map f16.trunc
