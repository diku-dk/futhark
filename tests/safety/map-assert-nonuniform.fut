-- Like map-assert-index.fut, but the map is nested and has nonuniform width.
-- ==
-- tags { no_webgpu }
-- input { [1i64, 3i64] }
-- output { [1i64, 1i64] }
-- input { [1i64, 5i64] }
-- error: i < 3

entry main [n] (ns: [n]i64) =
  #[flattening(only_full)]
  map (\n ->
         let is = opaque (iota n)
         let js = map (\i -> assert (i < 3) i) is
         in js[0] + 1)
      ns
