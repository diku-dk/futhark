-- Like size-expression-chain.fut, but with sections, whose transformations
-- are never equal.  The size expressions that mention them must not be
-- bound again at every occurrence.
-- ==
-- tags { no_webgpu }
-- input { [7u8, 0u8, 1u8, 2u8, 3u8, 4u8, 5u8, 6u8, 7u8, 8u8] }
-- output { [7u8, 8u8] }

def index_of_first p xs = loop i = 0 while i < length xs && !(p xs[i]) do i + 1

def span p xs = let i = index_of_first p xs in (take i xs, drop i xs)

entry main (s: []u8) =
  let ls = s
  let (_, ls) = span (== 0u8) ls
  let (_, ls) = span (== 1u8) ls
  let (_, ls) = span (== 2u8) ls
  let (_, ls) = span (== 3u8) ls
  let (_, ls) = span (== 4u8) ls
  let (_, ls) = span (== 5u8) ls
  let (_, ls) = span (== 6u8) ls
  let (_, ls) = span (== 7u8) ls
  in ls
