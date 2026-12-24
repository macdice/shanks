actor Main
  new create(env: Env) =>
    let s: String ref = String
    let bar: Foo iso = Foo.from_str(s)
class Foo
  new from_u8(v: U8) =>
    None
  new from_str(s: String ref) =>
    None
primitive Bar
  fun take_foo(foo: Foo iso) =>
    None
