use "pkg"
type MyFoo[B: Any val] is Foo[B]
actor Main
  new create(env: Env) =>
    let mk = MyFoo[U8]~create(U8(1))
    let v: Foo[U8] ref = mk()