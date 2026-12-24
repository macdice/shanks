primitive P
  fun f(): Bool =>
    let a: U16 = 300
    let b: U16 = 200
    ((a > b) and (b != 0)) or ((a xor b) == 0)
