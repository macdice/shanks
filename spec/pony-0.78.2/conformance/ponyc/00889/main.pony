class Inner
class Wrap
  new create(s: Inner box) => None
class Class
  let inner: Inner val = Inner
  fun apply(): Wrap iso =>
    let c: Class ref = Class
    recover Wrap(c.inner) end