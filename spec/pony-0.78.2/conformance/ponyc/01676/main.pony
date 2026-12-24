trait val Bar
trait val Baz
class Foo[A: Any val, B: Any val]
  fun foo(): None => None
  fun foo(): None iftype A <: Bar => None
  fun foo(): None iftype A <: Bar and B <: Baz => None