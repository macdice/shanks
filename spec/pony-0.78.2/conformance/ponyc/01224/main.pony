trait A
trait B
type AB is (A | B)
trait T1
  fun f(x: AB)
trait T2 is T1
  fun f(x: A)