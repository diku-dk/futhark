-- The size of each 'ls' is an expression that mentions the previous 'ls',
-- whose type mentions the one before it, and so on.  Compilation must not
-- take time exponential in the length of the chain.
-- ==
-- tags { no_webgpu }
-- input { [12u8, 0u8, 1u8, 2u8, 3u8, 4u8, 5u8, 6u8, 7u8, 8u8, 9u8, 10u8, 11u8, 12u8] }
-- output { [11u8, 12u8] }

def index_of_first p xs = loop i = 0 while i < length xs && !(p xs[i]) do i + 1

def span p xs = let i = index_of_first p xs in (take i xs, drop i xs)

def p0 (x: u8) = x == 0
def p1 (x: u8) = x == 1
def p2 (x: u8) = x == 2
def p3 (x: u8) = x == 3
def p4 (x: u8) = x == 4
def p5 (x: u8) = x == 5
def p6 (x: u8) = x == 6
def p7 (x: u8) = x == 7
def p8 (x: u8) = x == 8
def p9 (x: u8) = x == 9
def p10 (x: u8) = x == 10
def p11 (x: u8) = x == 11

entry main (s: []u8) =
  let ls = s
  let (_, ls) = span p0 ls
  let (_, ls) = span p1 ls
  let (_, ls) = span p2 ls
  let (_, ls) = span p3 ls
  let (_, ls) = span p4 ls
  let (_, ls) = span p5 ls
  let (_, ls) = span p6 ls
  let (_, ls) = span p7 ls
  let (_, ls) = span p8 ls
  let (_, ls) = span p9 ls
  let (_, ls) = span p10 ls
  let (_, ls) = span p11 ls
  in ls
