use @foo[None](x: (U8, U8))
actor Main
  new create(env: Env) =>
    @foo((0, 0))