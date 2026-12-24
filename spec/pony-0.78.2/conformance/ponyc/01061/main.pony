class Foo[A: Any val]
  fun foo(): None => None
  fun foo(): None iftype A <: Stringable val or A <: Hashable val => None