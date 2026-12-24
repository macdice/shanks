trait val Bar
trait val Baz is Bar
class Foo[A: Any val]
  fun foo(): None => None
  fun foo(): None iftype A <: Bar => None
  fun foo(): None iftype A <: Bar or A <: Baz => None