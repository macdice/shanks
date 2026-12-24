primitive P
  fun f(): U64 =>
    var i: U64 = 0
    var s: U64 = 0
    while true do
      i = i + 1
      if (i % 2) == 0 then continue end
      if i > 15 then break end
      s = s + i
    end
    s
