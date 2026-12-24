class Inner
class Wrap
  new create(s: Inner box) => None
class Class
  let inner: Inner val = Inner
  fun apply(): Wrap iso =>
    recover Wrap(this.inner) end