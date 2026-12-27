-- z may be in bounds, so the writes from empty rows cannot be ignored:
-- for shape = [0,3] and z = 2 the result is [1,0,1], not [1,0,0].
def f [m]
  (shape: {[m]i64 | \x -> Range x (0, inf)})
  (z: i64)
  : {[]i64 | \_ -> true} =
  let shp_rot = map (\i -> if i==0 then 0i64 else shape[i-1]) (iota m)
  let shp_scn = scan (+) 0i64 shp_rot
  let shp_ind = map2 (\shp ind -> if shp <= 0i64 then z else ind) shape shp_scn
  let aoa_len = if m > 0 then shp_scn[m-1] + shape[m-1] else 0
  let zeros = replicate aoa_len 0i64
  let vals = replicate m 1i64
  let res = scatter zeros shp_ind vals
  in res
