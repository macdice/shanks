use "pkg"
use @foo[Main]()
actor Main
  new create(env: Env) =>
    @foo()
    Foo()