class Bar
class Foo
  var create: U32
  fun f(a: (Foo | Bar)): Foo ? =>
    a as (Foo | Bar)