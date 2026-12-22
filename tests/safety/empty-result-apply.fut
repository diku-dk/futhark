-- A call with a statically empty result must still be evaluated, as its body
-- may fail.
-- ==
-- input { 0i64 } error: \(n > 0\)
-- input { 1i64 } output { empty([0]i64) }

#[noinline]
def f (n: i64) : []i64 = assert (n > 0) (iota 0)

def main (n: i64) = f n
