-- Two applications of a function with an existentially quantified
-- return size produce distinct sizes, even if the body determines it.
-- ==
-- error: Sizes "m.*" and "m.*" do not match

def mk (k: i64) : ?[m].[m]i64 = iota (k + 1)

entry main (k: i64) = map2 (+) (mk k) (mk k)
