use @foo[None](fn: Pointer[None] tag)
actor Main
  new create(env: Env) =>
    @foo(addressof fn[U32])
  fun fn[A: Any val]() ? => error