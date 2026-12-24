class Inner
  var x: USize = 0
class Outer
  embed inner: Inner = Inner
  fun test() =>
    inner.x = 1