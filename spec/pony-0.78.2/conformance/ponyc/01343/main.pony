primitive Bar
  fun foo[A: Any val = B, B: Any val](b: B) => None
actor Main
  new create(env: Env) =>
    Bar.foo(U8(1))
