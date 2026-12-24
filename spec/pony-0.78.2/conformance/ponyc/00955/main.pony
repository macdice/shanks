class Foo
  var x: U32 = 0
type AliasFoo is Foo
actor Main
  new create(env: Env) =>
    let f: AliasFoo = Foo
    f.x = 42