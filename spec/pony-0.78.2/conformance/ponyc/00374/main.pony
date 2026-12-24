use @foo[U32](a: Bool, b: U32)
class Foo
  fun f(x: U32) =>
    @foo(true, x, false)