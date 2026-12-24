trait val Bar
trait val Baz
trait val Qux
class Foo[A: Any val]
  fun foo(): None => None
  fun foo(): None iftype A <: Bar and A <: Baz and A <: Qux => None
  fun foo(): None iftype A <: Bar and A <: Baz => None