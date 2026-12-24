class Inner
  var x: USize = 0
class Outer
  let inner: Inner = Inner
actor Main
  let my_outer: Outer = Outer
  new create(env: Env) => None
  fun test() =>
    my_outer.inner.x = 1