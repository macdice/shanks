class Foo[A: Any val]
  new create(a: A) => None
actor Main
  new create(env: Env) =>
    let mk = Foo[U8]~create(1)