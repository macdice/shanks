class Inner
class Wrap
  new create(s: Inner box) => None
primitive Prim
  fun apply(inner: Inner iso): Wrap iso =>
    recover Wrap(consume inner) end