-- An anonymous size next to an existentially quantified size in a
-- return type annotation is still inferred from the body.
-- ==
-- input { 2i64 } output { [0i64, 1i64, 2i64] [1i64, 1i64] }

def mk (k: i64) : ?[m].([m]i64, []i64) = (iota (k + 1), replicate k 1)

entry main (k: i64) : (?[m].[m]i64, [k]i64) = mk k
