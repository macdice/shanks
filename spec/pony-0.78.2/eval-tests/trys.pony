primitive P
  fun f(): I64 =>
    var r: I64 = 5
    try
      r = r * 2
      error
    else
      r = r + 100
    end
    r
