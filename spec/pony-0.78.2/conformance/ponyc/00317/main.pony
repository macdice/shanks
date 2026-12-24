use "pkg"
use @foo[None](x: U32, y: U32)
actor Main
  new create(env: Env) =>
    @foo(0, 0)
    Foo()