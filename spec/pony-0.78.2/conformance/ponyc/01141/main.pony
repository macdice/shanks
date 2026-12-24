class Foo[A: Any val]
  new create() => None
actor Main
  new create(env: Env) =>
    let mk = Foo[U8]~create()
    let v: Foo[U8] ref = mk()