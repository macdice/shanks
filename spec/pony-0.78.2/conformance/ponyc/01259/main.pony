trait T1
  fun f()
trait T1b
  fun f()
trait T2
  fun g()
trait T3 is (T1 & T2)
interface Test
  fun z(t1: T1, t1b: T1b, t3: T3)