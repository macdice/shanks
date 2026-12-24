primitive Bar
  fun foo[A: Any val](a: A, b: A) => None
actor Main
  new create(env: Env) =>
    let x: String iso = recover iso String end
    Bar.foo(U8(1), consume x)
