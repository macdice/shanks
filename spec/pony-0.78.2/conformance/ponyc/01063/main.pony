trait Bar[A: Any val]
  fun bar(): None => None
  fun bar(): None iftype A <: Stringable val => None

class Foo[A: Any val] is Bar[A]