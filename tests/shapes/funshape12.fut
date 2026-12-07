-- A function returns a closure that refers to the existential size of an
-- array it captures.
-- ==
-- entry: lam letfun record
-- input { [1,2,3] } output { 2i64 }

def mk_lam (xs: []i32) =
  let ys = filter (> 1) xs
  in \(_: i64) -> length ys

entry lam (xs: []i32) = mk_lam xs 0

def mk_letfun (xs: []i32) =
  let ys = filter (> 1) xs
  let f (_: i64) = length ys
  in f

entry letfun (xs: []i32) = mk_letfun xs 0

def mk_record (xs: []i32) =
  let ys = filter (> 1) xs
  in {f = \(_: i64) -> length ys}

entry record (xs: []i32) = (mk_record xs).f 0
