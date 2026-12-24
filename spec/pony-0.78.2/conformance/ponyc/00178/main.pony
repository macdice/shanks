actor Main
  new create(env: Env) =>
    try let x: U8 = repeat U8(1) until error else U8(2) end end