class Inner
class Wrap
  new create(s: Inner box) => None
primitive Prim
  fun apply(): Wrap iso =>
    let inner: Inner iso = Inner
    recover Wrap(consume inner) end