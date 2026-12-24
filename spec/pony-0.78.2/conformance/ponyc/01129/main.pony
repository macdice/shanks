trait T
  fun ref f()
class Foo
  fun f(x: T box) =>
    x~f()