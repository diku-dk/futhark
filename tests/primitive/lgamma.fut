-- ==
-- tags { no_webgpu no_metal }
-- entry: lgammaf32
-- input { [1.0f32, 4.0f32, 0f32, -0f32, -1f32] }
-- output { [0f32, 1.7917594692280554f32, f32.inf, f32.inf, f32.inf] }

-- ==
-- entry: lgammaf64
-- input { [1.0, 4.0, 0.0, -0.0, -1.0] }
-- output { [0f64, 1.7917594692280554f64, f64.inf, f64.inf, f64.inf] }

entry lgammaf32 = map f32.lgamma
entry lgammaf64 = map f64.lgamma
