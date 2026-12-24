class Foo[A: Any val]
  fun foo(): None => None
  fun foo(): None iftype (A | None) <: Stringable val => None