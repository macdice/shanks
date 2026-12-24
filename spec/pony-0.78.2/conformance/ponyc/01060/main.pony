class Foo[A: Any val, B: Any val]
  fun foo(): None => None
  fun foo(): None iftype A <: Stringable val and B <: Stringable val => None