-- A record with a field of unit type can be passed from one entry point to
-- another.
-- ==
-- entry: unrec
-- script input { rec 5i32 } output { 5i32 }

entry rec (x: i32) : {a: i32, b: ()} = {a = x, b = ()}

entry unrec (r: {a: i32, b: ()}) : i32 = r.a
