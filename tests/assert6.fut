-- Maintain assertions even though this might otherwise be closed-form
-- optimised.
-- ==
-- input { 10i64 3i64 }
-- error: i < 5

def main (n: i64) (k: i64) =
  loop acc = 0 for i < n do assert (i < 5) (acc + k)
