-- A scan over i8 nested in a map, followed by indexing of the scan result.
-- ==
-- input { 1i64 } output { [0i8, 1i8, 2i8, 3i8, 4i8, 5i8, 6i8] }
-- input { 100i64 } output { [86i8, -70i8, 30i8, -126i8, -26i8, 74i8, -82i8] }

entry main (n: i64) =
  map (\k -> scan (+) 0 (map (\i -> i8.i64 (i + k)) (iota n)) |> last) (iota 7)
