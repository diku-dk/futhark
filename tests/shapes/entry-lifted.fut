module m
  : {
      type~ t
      val mk : i64 -> *t
    } = {
  type~ t = #foo ([]i32) | #bar ([]i32)
  def mk (n: i64) : *t = #foo (replicate n 0) : #foo ([n]i32) | #bar ([0]i32)
}

def main n = m.mk n
