class Foo[A: Any val]
  new create(a: A) => None
type Bar is Foo[U8]
actor Main
  new create(env: Env) =>
    let mk = Bar~create(U8(1))