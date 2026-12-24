primitive P
  fun f(): U128 =>
    var a: U128 = 0
    var b: U128 = 1
    var i: U32 = 0
    while i < 150 do
      let t = a + b
      a = b
      b = t
      i = i + 1
    end
    a
