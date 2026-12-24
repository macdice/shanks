class Inner
class Wrap
  new create(s: Inner box) => None
primitive Prim
  fun apply(): Wrap iso =>
    var inner: Inner val = Inner
    recover Wrap(inner) end