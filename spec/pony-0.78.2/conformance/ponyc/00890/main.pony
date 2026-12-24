class Inner
class Wrap
  new create(s: Inner box) => None
class Class
  let inner: Inner val = Inner
  fun apply(c: Class ref): Wrap iso =>
    recover Wrap(c.inner) end