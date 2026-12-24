class Foo[A: Any val]
  fun foo(): None => None
  fun foo(): None iftype String <: Stringable val => None