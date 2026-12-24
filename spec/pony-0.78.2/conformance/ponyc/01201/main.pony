interface Baz
class Bar is Baz
class Foo is Baz
  var create: U32
  fun box f(a: (Foo, Bar)): (Baz, Baz) ? =>
    a as (Baz, Baz)