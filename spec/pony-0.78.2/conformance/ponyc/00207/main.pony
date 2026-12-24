actor Main
  fun a(): U8 =>
    try while true do break U8(3) else error end else U8(0) end
  new create(env: Env) =>
    a()