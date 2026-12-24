class Foo
  fun get_foo(): Foo => Foo
actor Main
  embed foo: Foo
  let x: U64
  new create(env: Env) =>
    (foo, x) = (Foo.get_foo(), 42)