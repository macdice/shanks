class Inner
  let x: U64
  new create(x': U64) => x = x'
class Outer
  let inner: Inner
  new create() =>
    inner = Inner(42)
  fun get_x(): U64 => inner.x
actor Main
  var _o: (Outer | None)
  new create(env: Env) =>
    _o = Outer
    let x = match _o
    | let o: Outer => o.get_x()
    else 0
    end