use @foo[None]()
trait Foo
  fun apply() =>
    @foo()
actor Main is Foo
  new create(env: Env) =>
    None