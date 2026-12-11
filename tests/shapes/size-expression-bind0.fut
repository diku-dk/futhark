-- A size expression in a type expression may not bind names.
-- ==
-- error: Size expression with binding is forbidden

entry main (n: i64) =
  let a = replicate (n * 2) 0i32 :> [(\x -> x * 2) n]i32
  in length a
