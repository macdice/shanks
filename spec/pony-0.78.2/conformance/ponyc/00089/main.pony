use @foo[None]()
interface Foo
  fun apply() =>
    @foo()
actor Main
  new create(env: Env) =>
    None