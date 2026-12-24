primitive Bar
  fun foo[A: Any val](a: A, b: A) => None
actor Main
  new create(env: Env) =>
    Bar.foo(U8(1), USize(2))
