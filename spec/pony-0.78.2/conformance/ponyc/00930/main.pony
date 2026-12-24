class Inner
class Foo
  let _t: Inner val
  new create() => _t = Inner
  fun box get(): Inner val =>
    recover _t end
