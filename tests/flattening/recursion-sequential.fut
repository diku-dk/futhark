-- A recursive function without parallelism of its own, called inside a
-- map, is lifted rather than called inside a kernel, as kernels cannot
-- recurse.
-- ==
-- entry: fact_map
-- input { [0i64, 1i64, 5i64, 10i64] } output { [1i64, 1i64, 120i64, 3628800i64] }

-- ==
-- entry: fib_sum
-- input { [0, 1, 7, 10] } output { 69 }

def fact (n: i64) : i64 = if n <= 1 then 1 else n * fact (n - 1)
def fib (n: i32) : i32 = if n < 2 then n else fib (n - 1) + fib (n - 2)

entry fact_map (xs: []i64) = map fact xs
entry fib_sum (xs: []i32) = reduce (+) 0 (map fib xs)
