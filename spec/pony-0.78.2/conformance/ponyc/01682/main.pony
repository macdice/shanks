trait val Bar
trait val Baz
class Foo[A: Any val]
  fun foo(): None => None
  fun foo(): None iftype A <: Bar and A <: Baz => None
  fun foo(): None iftype A <: Bar and A <: Baz => None