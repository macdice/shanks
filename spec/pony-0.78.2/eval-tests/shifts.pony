primitive P
  fun f(): I16 =>
    var n: U16 = 3
    var x: I16 = -100
    (x >> n) + (x << 2) + (I16(5) and 3)
