use @exit[None](code: I32)
actor Main
  new create(env: Env) =>
    try @exit(error) end