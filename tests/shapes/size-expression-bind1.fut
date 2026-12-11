-- A size expression in a parameter type may not bind names.
-- ==
-- error: Size expression with binding is forbidden

entry main (n: i64) (xs: [(\x -> x * 2) n]i32) = length xs
