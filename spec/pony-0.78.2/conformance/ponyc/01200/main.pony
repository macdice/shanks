trait Baz
class Bar is Baz
class Foo
  var create: U32
  fun f(a: Bar): Baz ? =>
    a as Baz