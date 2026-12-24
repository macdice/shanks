class Inner
class Wrap
  new create(s: Inner box) => None
primitive Prim
  fun apply(inner: Inner ref): Wrap iso =>
    recover Wrap(inner) end