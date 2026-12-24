class Inner
class Wrap
  new create(s: Inner box) => None
primitive Prim
  fun apply(): Wrap iso =>
    let inner: Inner ref = Inner
    recover Wrap(inner) end