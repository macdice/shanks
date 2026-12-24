use "pkg"
use @foo[None](x: Pointer[Main])
actor Main
  new create(env: Env) =>
    @foo(Pointer[Main])
    Foo()