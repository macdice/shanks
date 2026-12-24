class Foo[A: Any val]
  let _a: A
  new create(a: A) => _a = a
  fun get(): A => _a
actor Main
  new create(env: Env) =>
    let mk = Foo[U8]~create(42)
    let foo = mk()
    let n: U8 = foo.get()