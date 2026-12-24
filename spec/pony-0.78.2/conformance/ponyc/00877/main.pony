class Inner
class Wrap
  new create(s: Inner box) => None
class Class
  var inner: Inner val = Inner
  fun apply(): Wrap iso =>
    recover Wrap(inner) end