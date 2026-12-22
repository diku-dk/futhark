-- A constant gets an existential size through a size-lifted abbreviation.
-- ==
-- input { 0i64 } output { [1i64, 2i64, 1i64, 2i64] }

type~ t = []i64

def a : t = [1, 2]

entry main (_: i64) = a ++ a
