-- A recursive higher-order function whose function parameter follows
-- an order-zero one, so that a closure is constructed in its
-- definition.
-- ==
-- entry: direct
-- input { 0i64 } output { 5i64 }
-- input { 4i64 } output { 5i64 }

-- ==
-- entry: in_record
-- input { 4i64 } output { 5i64 }

def f (n: i64) (g: i64 -> i64) : i64 =
  if n == 0 then g 0 else f (n - 1) g

def r (n: i64) (p: {g: i64 -> i64}) : i64 =
  if n == 0 then p.g 0 else r (n - 1) p

entry direct (n: i64) = f n (+ 5)
entry in_record (n: i64) = r n {g = (+ 5)}
