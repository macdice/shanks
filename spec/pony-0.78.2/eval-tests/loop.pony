primitive P
  fun f(): U32 =>
    var x: U32 = 1
    var i: U32 = 0
    while i < 10 do x = x * 3; i = i + 1 end
    if x > 100 then x - 1 else x end
