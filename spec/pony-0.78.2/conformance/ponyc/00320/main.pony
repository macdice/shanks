use @foo[U64]()
actor Main
  new create(env: Env) =>
    @foo()
    @foo[U32]()