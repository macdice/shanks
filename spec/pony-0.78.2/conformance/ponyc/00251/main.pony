interface I
  fun @foo()
actor Main
  new create(env: Env) =>
    I.foo()