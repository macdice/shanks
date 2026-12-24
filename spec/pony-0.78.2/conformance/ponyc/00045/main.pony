actor Main
  new create(env: Env) =>
    _foo(true)

  fun tag _foo(x: Bool): Bool =>
    if x then return error end
    x