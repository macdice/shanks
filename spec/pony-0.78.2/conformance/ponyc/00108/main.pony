class Foo[A]
  new create[B: Any val = U8](a: A, b: B) => None
actor Main
  new create(env: Env) =>
    let y = Foo[String].create("x", U8(1))
    Foo[String].create("x", U8(1)) is y