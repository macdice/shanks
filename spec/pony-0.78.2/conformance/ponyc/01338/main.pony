primitive Bar
  fun foo[A: Any val](a: A) => None
actor Main
  new create(env: Env) =>
    Bar.foo(1)
