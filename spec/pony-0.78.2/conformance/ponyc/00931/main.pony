class Inner
class Foo
  let _t: Inner box
  new create(t': Inner box) => _t = t'
  fun box get(): Inner val =>
    recover val _t end
