primitive Bar
  fun foo[A: Any val](x: U8) => None
actor Main
  new create(env: Env) =>
    Bar.foo(U8(1))
