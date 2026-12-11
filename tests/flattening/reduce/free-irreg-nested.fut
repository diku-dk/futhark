-- An irregular array that is free in a middle map and again in the
-- redomap nested inside it, so the replicated view constructed for
-- the middle map is itself turned into a view for the inner redomap
-- (a view of a view).
--
-- The Replicate is suboptimal: it comes from the range checks of the
-- 'iota n's, which are repeated because 'n' is not known to be
-- non-negative (only entry point sizes are).
-- ==
-- input { [1i64,4i64,0i64,3i64] }
-- auto output
-- structure gpu { Replicate 1 /SegScan 2 }

def main (ns: []i64) =
  #[flattening(only_full)]
  map (\n ->
         let ys = opaque (map (2 *) (iota n))
         in i64.sum (#[flattening(only_full)]
                     map (\m -> i64.sum (map (\i -> ys[i] + m) (iota n))) (iota n)))
      ns
