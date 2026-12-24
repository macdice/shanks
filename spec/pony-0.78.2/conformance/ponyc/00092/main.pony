use @foo[None]()
trait Foo
  be apply() =>
    @foo()
actor Main is Foo
  new create(env: Env) =>
    None