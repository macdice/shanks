class Inner
  var x: USize = 0
class Outer
  let inner: Inner = Inner
  fun val test() =>
    inner.x = 1