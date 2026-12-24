trait val Bar
class Foo
  fun foo[A: Any val](a: A): None => None
  fun foo[A: Any val](a: A): None iftype A <: Bar => None