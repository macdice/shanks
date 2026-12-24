class Inner
class Wrap
  new create(s: Inner box) => None
class Class
  fun ref inner(): Inner val => Inner
  fun ref apply(): Wrap iso =>
    recover Wrap(inner()) end