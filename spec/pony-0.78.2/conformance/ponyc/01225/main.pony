trait A
trait B
type AB is (A | B)
trait T1
  fun f(x: A)
trait T2
  fun f(x: AB)
trait T3 is (T1 & T2)
  fun f(x: AB)