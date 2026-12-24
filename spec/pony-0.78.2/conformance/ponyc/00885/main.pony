class Inner
class Wrap
  new create(s: Inner box) => None
class Class
  var inner: Inner iso = recover Inner end
  fun ref apply(): Wrap iso =>
    recover Wrap(inner = recover Inner end) end