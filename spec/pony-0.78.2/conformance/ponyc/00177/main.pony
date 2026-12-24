actor Main
  new create(env: Env) =>
    try let x: U8 = while error do U8(1) else U8(2) end end