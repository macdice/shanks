use @foo[None](i: Pointer[U32])
actor Main
  fun create(env: Env) =>
    @foo(addressof U32(0))