class Foo[A: Any val]
  let _a: A
  new create(a: A) => _a = a
actor Main
  new create(env: Env) =>
    let mk = Foo[U32]~create(U32(1))
    let v: Foo[U32] ref = mk()