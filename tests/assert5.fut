-- After fusion and CSE, a certificate that is a copy of another
-- certificate is used only on the result of a map.
-- ==
-- input { [1i64, 2i64] [3i64, 4i64] } output { [1i64, -62i64] [1i64, 0i64] }

entry main [n] (xs: [n]i64) (zs: [n]i64) =
  ( map2 (\x z ->
            x - i64.i32 (i64.popc ((x ** (i64.f32 (f32.i64 (x / (((((x | (x // ((z % (x | 1)) | 1))) + x) ** x) %% x) | x))) & x)) - x)))
         xs zs
  , map2 (\x z ->
            (i64.i32 (i64.popc (i64.neg ((2 // ((z % (x | 1)) | 1)) ^ (2 // ((z % (x | 1)) | 1))))) & x) + (x & z))
         xs zs )
