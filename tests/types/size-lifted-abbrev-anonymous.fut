-- An anonymous size argument to a type abbreviation must be used
-- constructively, just like an explicitly quantified size.  Otherwise
-- the size of a value of type 'u' cannot be determined.
-- ==
-- error: anonymous-nonconstructive

type t [n] = [n + 1]i32

type~ u = t []

def mk (k: i64) : u = iota (k + 1) |> map i32.i64

entry main (k: i64) = length (mk k)
