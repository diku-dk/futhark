-- Integer exponentiation with an exponent k for which k - 1 is negative as a
-- signed integer.
-- ==
-- tags { autodiff }

-- ==
-- entry: fwd
-- input { 3f32 0i32 } output { 0f32 }

entry fwd (x: f32) (k: i32) = jvp (\x -> f32.i32 (i32.f32 x ** k)) x 1

-- ==
-- entry: rev
-- input { 3f32 0i32 } output { 0f32 }

entry rev (x: f32) (k: i32) = vjp (\x -> f32.i32 (i32.f32 x ** k)) x 1

-- ==
-- entry: fwd_unsigned
-- input { 1u8 200u8 } output { 200u8 }

entry fwd_unsigned (x: u8) (k: u8) = jvp (\x -> x ** k) x 1

-- ==
-- entry: rev_unsigned
-- input { 1u8 200u8 } output { 200u8 }

entry rev_unsigned (x: u8) (k: u8) = vjp (\x -> x ** k) x 1
