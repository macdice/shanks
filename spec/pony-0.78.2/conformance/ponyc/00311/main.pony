use "pkg"
use @foo[None](x: Main)
actor Main
  new create(env: Env) =>
    @foo(this)
    Foo()