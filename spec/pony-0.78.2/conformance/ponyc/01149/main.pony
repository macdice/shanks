use "pkg"
type MyFoo is Foo[U8]
actor Main
  new create(env: Env) =>
    let mk = MyFoo~create(U8(1))