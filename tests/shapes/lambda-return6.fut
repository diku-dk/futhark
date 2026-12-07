-- A lambda whose result size is its own parameter, passed where the expected
-- result type is a lifted type parameter. The size of the result of the
-- application is existential.
-- ==
-- input { 3i64 } output { [0i32, 0i32, 0i32] }

def lifted '~b (f: i64 -> b) (x: i64) : b = f x

entry main (x: i64) = lifted (\n -> replicate n 0i32) x
