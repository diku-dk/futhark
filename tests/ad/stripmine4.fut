-- Stripmining with depth 3 must give the loop body the right iteration
-- index.
-- ==
-- tags { autodiff }
-- input { 30i64 1f32 } output { 436f32 }

entry main (k: i64) (a: f32) =
  vjp (\a -> #[stripmine(3)] loop x = a for i < k do x + a * f32.i64 i) a 1
