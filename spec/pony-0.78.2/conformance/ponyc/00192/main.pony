use @f[None](a: U8, ...)
actor Main
  new create(env: Env) =>
    try @f(U8(1), error) end