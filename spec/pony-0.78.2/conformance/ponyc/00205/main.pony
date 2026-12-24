actor Main
  fun a(): U8 =>
    try repeat break U8(3) until false else error end else U8(0) end
  new create(env: Env) =>
    a()