-- Assertions must not be lost when they are attached to the result of a body
-- that is flattened.
-- ==
-- tags { no_webgpu }
-- entry: branch loop_ function uniform_function
-- input { [1i64, 20i64] }
-- error: z > 50

def check 'a (n: i64) (x: a) : a =
  let z = i64.sum (opaque (iota n))
  in assert (z > 50) x

entry branch (ns: []i64) =
  #[flattening(only_full)]
  map (\n ->
         let xs = opaque (iota n)
         in i64.sum (if n < 5 then check n xs else opaque (scan (+) 0 xs)))
      ns

entry loop_ (ns: []i64) =
  #[flattening(only_full)]
  map (\n ->
         let (xs, ys) =
           loop (xs, ys) = (opaque (iota n), opaque (replicate n 3))
           for _i < 3 do
             (check n ys, xs)
         in i64.sum xs - i64.sum ys)
      ns

#[noinline]
def f [n] (xs: [n]i64) : [n]i64 = check n xs

entry function (ns: []i64) =
  #[flattening(only_full)]
  map (\n -> i64.sum (f (opaque (iota n)))) ns

entry uniform_function (ns: []i64) =
  #[flattening(only_full)]
  map (\n -> i64.sum (f (opaque (replicate 3 n)))) ns
