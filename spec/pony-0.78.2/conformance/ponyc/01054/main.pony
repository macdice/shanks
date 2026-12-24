class Foo[A: Any val]
  fun foo(): None iftype A <: Stringable val => None
  fun foo(): None iftype A <: Hashable val => None