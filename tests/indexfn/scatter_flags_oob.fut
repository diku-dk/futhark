-- Like scatter_flags_unknown_bounds.fut, but empty rows are provably out of bounds.
def f [m]
  (shape: {[m]i64 | \x -> Range x (0, inf)})
  : {[]i64 | \_ -> true} =
  let shp_rot = map (\i -> if i==0 then 0i64 else shape[i-1]) (iota m)
  let shp_scn = scan (+) 0i64 shp_rot
  let shp_ind = map2 (\shp ind -> if shp <= 0i64 then -1i64 else ind) shape shp_scn
  let aoa_len = if m > 0 then shp_scn[m-1] + shape[m-1] else 0
  let zeros = replicate aoa_len 0i64
  let vals = replicate m 1i64
  let res = scatter zeros shp_ind vals
  in res
