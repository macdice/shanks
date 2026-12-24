use @foo[None](fn: Pointer[None] tag)
interface I
  fun foo(x: U32)
actor Main
  new create(env: Env) =>
    let i: I = this
    @foo(addressof i.foo)
  fun foo(x: Any) => None