class Foo[A: Any val]
  fun foo(): None => None
  fun foo(): None iftype A <: Stringable val => None
  be foo() iftype A <: Hashable val => None