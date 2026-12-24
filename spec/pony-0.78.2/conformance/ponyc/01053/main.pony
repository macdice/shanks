class Foo[A: Any val]
  fun foo(): None => None
  be foo() iftype A <: Stringable val => None