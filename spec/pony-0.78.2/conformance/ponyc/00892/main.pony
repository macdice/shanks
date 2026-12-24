class Inner
class Wrap
  new create(s: Inner box) => None
class Class
  new create() => None
  fun inner(c: Class): Inner val => Inner
  fun apply(): Wrap iso =>
    recover Wrap(inner(Class)) end