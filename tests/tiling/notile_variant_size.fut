-- The tiled reduction uses an array whose size is variant to the
-- threads, so the prelude cannot store it for every thread.

-- The size of 't' is computed before the loop.
-- ==
-- entry: loop_body
-- input { [1i64, 2i64, 3i64] [0i64, 2i64] 2i64 }
-- output { [6i64, 11i64] }

entry loop_body (xs: []i64) (ks: []i64) (m: i64) =
  #[flattening(only_outer)]
  map (\k ->
         loop acc = 0
         for i < m do
           let t = scan (+) 0 (replicate (k + 1) i)
           in acc + i64.sum (map (\x -> x * t[x % (k + 1)]) xs))
      ks

-- The size of 'a' is the thread index.
-- ==
-- entry: thread_index
-- input { [0i64, 1i64, 2i64, 3i64] 4i64 }
-- output { [6i64, 6i64, 6i64, 10i64] }

entry thread_index (xs: []i64) (n: i64) =
  #[flattening(only_outer)]
  map (\i ->
         let a = scan (+) 0 (iota i)
         in i64.sum (map (\x -> if x < i then x * a[x] else x) xs))
      (iota n)

-- As above, but the reduction is in a loop.
-- ==
-- entry: thread_index_loop
-- input { [0i64, 1i64, 2i64, 3i64] 4i64 2i64 }
-- output { [12i64, 13i64, 14i64, 23i64] }

entry thread_index_loop (xs: []i64) (n: i64) (m: i64) =
  #[flattening(only_outer)]
  map (\i ->
         let a = scan (+) 0 (iota i)
         in loop acc = 0
            for j < m do
              acc + i64.sum (map (\x -> if x < i then x * a[x] + j else x) xs))
      (iota n)
