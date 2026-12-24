use @pony_ctx[Pointer[None]]()
actor Main
  new create(env: Env) =>
    @pony_ctx()