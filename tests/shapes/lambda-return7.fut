-- As lambda-return6.fut, but with an unlifted type parameter, which cannot be
-- instantiated with a type of existential size.
-- ==
-- error: anonymous sizes

def unlifted 'b (f: i64 -> b) (x: i64) : b = f x

entry main (x: i64) = unlifted (\n -> replicate n 0i32) x
