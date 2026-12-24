class Foo[A: Any val, B: Any val]
  fun foo(): None => None
  fun foo(): None iftype (A, B) <: Stringable val => None