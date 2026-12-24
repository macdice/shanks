actor Main
  new create(env: Env) =>
    var token = U8(1)
    repeat
      (token, let source) = (U8(1), U8(2))
    until token == 2 end