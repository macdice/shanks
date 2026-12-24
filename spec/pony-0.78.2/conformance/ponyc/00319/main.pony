use "pkg"
use @foo[U64]()
actor Main
  new create(env: Env) =>
    @foo()
    Foo()