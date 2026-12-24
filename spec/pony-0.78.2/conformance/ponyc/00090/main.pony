use @foo[None]()
interface Foo
  be apply() =>
    @foo()
actor Main
  new create(env: Env) =>
    None