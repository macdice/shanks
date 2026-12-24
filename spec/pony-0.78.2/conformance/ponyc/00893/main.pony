class Inner
class Wrap
  new create(s: Inner box) => None
class Class
  fun inner(): Inner => Inner
  fun apply(): Wrap iso =>
    recover Wrap(inner()) end