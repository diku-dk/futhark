-- Ranges spanning more than half of the range of their element type.
-- ==
-- entry: decr_i8
-- input { 2i8 -128i8 } output { 130i64 }

-- ==
-- entry: sexcl_i8
-- input { -127i8 0i8 3i8 } output { 2i64 }

-- ==
-- entry: sdecr_i8
-- input { -1i8 127i8 -128i8 } error: invalid

entry decr_i8 (a: i8) (b: i8) = length (a..>b)
entry sexcl_i8 (a: i8) (b: i8) (c: i8) = length (a..b..<c)
entry sdecr_i8 (a: i8) (b: i8) (c: i8) = length (a..b..>c)
