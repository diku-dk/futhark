-- Comparing values being differentiated with == and !=.

-- ==
-- tags { autodiff }

-- ==
-- entry: rev
-- input { 2f32 } output { 3f32 }

entry rev (x: f32) = vjp (\x -> if x == x then x * 3 else x * 5) x 1

-- ==
-- entry: fwd
-- input { 2f32 } output { 5f32 }

entry fwd (x: f32) = jvp (\x -> if x != x then x * 3 else x * 5) x 1

-- ==
-- entry: unsigned
-- input { 2f32 } output { 3f32 }

entry unsigned (x: f32) = jvp (\x -> if u32.f32 x == 2 then x * 3 else x * 5) x 1
