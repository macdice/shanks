use "pkg"
use @foo[None](x: U64)
actor Main
  new create(env: Env) =>
    @foo(0)
    Foo()