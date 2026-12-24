trait val Bar
interface Processable[A: Any val]
  fun process(): I32
  fun process(): I32 iftype A <: Bar
class Container[A: Any val] is Processable[A]
  fun process(): I32 => 0
  fun process(): I32 iftype A <: Bar => 1