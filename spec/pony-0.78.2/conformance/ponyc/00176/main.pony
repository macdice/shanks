actor Main
  new create(env: Env) =>
    try let x: U8 = if error then U8(1) else U8(2) end end