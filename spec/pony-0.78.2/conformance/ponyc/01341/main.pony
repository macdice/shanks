primitive Bar
  fun foo[A: Any val](a: A, b: U8 = 0) => None
actor Main
  new create(env: Env) =>
    Bar.foo(where b = U8(1))
