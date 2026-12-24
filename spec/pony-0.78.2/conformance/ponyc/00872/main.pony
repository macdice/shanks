class Inner
class Wrap
  new create(s: Inner box) => None
primitive Prim
  fun apply(): Wrap iso =>
    var inner: Inner iso = Inner
    recover Wrap(consume inner) end