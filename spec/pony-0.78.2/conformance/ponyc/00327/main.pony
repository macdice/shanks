class Inner
  let x: U64
  new create(x': U64) => x = x'
class Outer
  let inner: Inner
  new create() =>
    inner = Inner(42)
  fun get_x(): U64 => inner.x
actor Main
  new create(env: Env) =>
    let o = Outer
    let x = o.get_x()