actor Main
  new create(env: Env) =>
    let bar: (Foo iso | String ref) = Foo.from_u8(123)
class Foo
  new from_u8(v: U8) =>
    None
  new from_str(s: String ref) =>
    None
primitive Bar
  fun take_foo(foo: Foo iso) =>
    None
