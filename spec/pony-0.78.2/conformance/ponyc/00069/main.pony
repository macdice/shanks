use @foo[None](fn: Pointer[None] tag)
actor Main
  new create(env: Env) =>
    @foo(addressof fn)
  fun fn[A]() => None