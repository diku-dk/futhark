-- An array that may be the destination is read through existential memory
-- while the source is live, so the source must not be put in the destination.
-- ==
-- tags { no_webgpu }
-- entry: branch_after_source branch_before_source loop_result loop_param call_result
-- input { [[10i32, 20i32], [30i32, 40i32]] [1i32, 2i32] true }
-- output { [[2i32, 3i32], [30i32, 40i32]] 10i32 }

-- ==
-- entry: existential_destination
-- input { [[10i32, 20i32], [30i32, 40i32]] [[50i32, 60i32], [70i32, 80i32]] [1i32, 2i32] true }
-- output { [[2i32, 3i32], [30i32, 40i32]] 10i32 }

-- ==
-- entry: loop_body_result
-- input { [[10i32, 20i32], [30i32, 40i32]] [1i32, 2i32] true }
-- output { [[2i32, 3i32], [30i32, 40i32]] 11i32 }

-- ==
-- entry: map_reads_branch
-- input { [10i32, 20i32, 30i32, 40i32] [0i32, 0i32, 0i32, 0i32] [[1i32, 2i32], [3i32, 4i32], [5i32, 6i32], [7i32, 8i32]] 2i64 true }
-- output { [13i32, 27i32, 30i32, 40i32] }

entry branch_after_source [n] (y: *[2][n]i32) (a: [n]i32) (c: bool) =
  let b = map (+ 1) a
  let w = if c then y[0] else a
  let s = w[0]
  let y[0] = b
  in (y, s)

entry branch_before_source [n] (y: *[2][n]i32) (a: [n]i32) (c: bool) =
  let w = if c then y[0] else a
  let b = map (+ 1) a
  let s = w[0] + b[1] - b[1]
  let y[0] = b
  in (y, s)

entry loop_result [n] (y: *[2][n]i32) (a: [n]i32) (c: bool) =
  let b = map (+ 1) a
  let w = loop w = y[0] for _i < i64.bool c do if w[0] > 100 then a else w
  let s = w[0]
  let y[0] = b
  in (y, s)

entry loop_param [n] (y: *[2][n]i32) (a: [n]i32) (c: bool) =
  let b = map (+ 1) a
  let (_, s) =
    loop (w, s) = (y[0], 0) for _i < i64.bool c do (if w[0] > 100 then a else w, s + w[0])
  let y[0] = b
  in (y, s)

entry loop_body_result [n] (y: *[2][n]i32) (a: [n]i32) (c: bool) =
  let b = map (+ 1) a
  let (_, s) =
    loop (w, s) = (a, 0) for _i < i64.bool c + 1 do (if w[0] > 100 then a else y[0], s + w[0])
  let y[0] = b
  in (y, s)

#[noinline]
def pass [n] (x: [n]i32) : [n]i32 = x

entry call_result [n] (y: *[2][n]i32) (a: [n]i32) (c: bool) =
  let w = if c then pass y[0] else pass a
  let b = map (+ 1) a
  let s = w[0] + b[1] - b[1]
  let y[0] = b
  in (y, s)

entry existential_destination [n] (y0: *[2][n]i32) (y1: *[2][n]i32) (a: [n]i32) (c: bool) =
  let z = if c then y0 else y1
  let b = map (+ 1) a
  let s = y0[0, 0] + b[1] - b[1]
  let z[0] = b
  in (z, s)

entry map_reads_branch [n] [m] (acc: *[n]i32) (other: [n]i32) (xss: [n][m]i32) (k: i64) (c: bool) =
  let w = if c then acc else other
  in acc with [:k] = map2 (+) w[:k] (map i32.sum xss[:k])
