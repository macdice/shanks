actor Main
  fun a(): U8 =>
    try repeat error until false else U8(2) end else U8(0) end
  new create(env: Env) =>
    a()