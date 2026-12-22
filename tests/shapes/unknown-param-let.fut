-- A size going out of scope may not become an existential size that occurs only
-- in a function parameter, as no value determines it.
-- ==
-- error: Unknown size.*in parameter

def w [k] (_: [k]i64 -> i64) = k

entry main (n: i64) = w (let ys = iota n in \(_: [length ys]i64) -> 0)
