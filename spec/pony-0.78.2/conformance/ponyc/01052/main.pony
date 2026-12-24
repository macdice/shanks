interface Foo[A: Any val]
  fun foo(): None
  fun foo(): None iftype A <: Stringable val