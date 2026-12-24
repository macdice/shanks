actor Main
  let _env: Env
  new create(env: Env) =>
    _env = env
    foo()
  fun foo(env: Env = _env) =>
    None