-- The size of 'b' becomes existential when 'iota' is passed, after
-- the lambda has already been given a parameter of that size.
-- ==
-- error: Existential size would appear

def comp '~b (f: b -> i64) (g: i64 -> b) (x: i64) = f (g x)

def main (n: i64) = comp (\_ -> 0) iota n
