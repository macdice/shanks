trait val Bar
class Foo[A: Any val]
  fun foo(): None ? => error
  fun foo(): None iftype A <: Bar ? => error