-- CSE of two calls that return arrays of an existential size, where the second
-- call has a certificate that the first does not.
-- ==
-- input { true 5i64 1i64 } output { 14i64 }
-- input { false 5i64 3i64 } output { 10i64 }
-- input { true 5i64 0i64 } error: k > 0

#[noinline]
def f (n: i64) : []i64 = filter (> 2) (iota n)

#[noinline]
def sum (xs: []i64) = i64.sum xs

-- Not inlined, as the inliner does its own CSE.
#[noinline]
def g (b: bool) (n: i64) (k: i64) =
  let xs = f n
  let ys = if b then f (assert (k > 0) n) else 0..<k
  in sum xs + sum ys

entry main (b: bool) (n: i64) (k: i64) = g b n k
