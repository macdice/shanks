use "pkg"
use @foo[None](x: USize)
actor Main
  new create(env: Env) =>
    @foo(0)
    Foo()