trait val Bar
trait val Baz
interface Processable[A: Any val]
  fun process(): I32
  fun process(): I32 iftype A <: Bar
class Container[A: Any val] is Processable[A]
  fun process(): I32 => 0
  fun process(): I32 iftype A <: Baz => 1