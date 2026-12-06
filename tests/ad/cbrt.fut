-- ==
-- tags { autodiff }
-- entry: fwd_f16 rev_f16
-- input { 0.3f16 } output { 0.7438f16 }

-- ==
-- entry: fwd_f32 rev_f32
-- input { 0.3f32 } output { 0.743814f32 }

-- ==
-- entry: fwd_f64 rev_f64
-- input { 0.3f64 } output { 0.7438143889801884f64 }

entry fwd_f16 (x: f16) = jvp f16.cbrt x 1
entry rev_f16 (x: f16) = vjp f16.cbrt x 1
entry fwd_f32 (x: f32) = jvp f32.cbrt x 1
entry rev_f32 (x: f32) = vjp f32.cbrt x 1
entry fwd_f64 (x: f64) = jvp f64.cbrt x 1
entry rev_f64 (x: f64) = vjp f64.cbrt x 1
