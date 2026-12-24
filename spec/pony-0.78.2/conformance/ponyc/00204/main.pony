actor Main
  new create(env: Env) =>
    try repeat break U8(3) until false else error end end