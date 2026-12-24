class Foo[A: Any val]
  fun bar(): None => None
  fun bar(): None iftype A <: Stringable val => None
  fun baz(bar: U32) => None