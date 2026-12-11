-- ==
-- tags { no_webgpu no_metal }
-- entry: gamma64
-- input { [1.0, 4.0, 0.0, -0.0, -1.0] }
-- output { [1f64, 6f64, f64.inf, -f64.inf, f64.nan] }

-- ==
-- entry: gamma32
-- input { [1f32, 4f32, 0f32, -0f32, -1f32] }
-- output { [1f32, 6f32, f32.inf, -f32.inf, f32.nan] }

entry gamma64 = map f64.gamma
entry gamma32 = map f32.gamma
