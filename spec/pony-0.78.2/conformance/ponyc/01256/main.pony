trait T1
  fun f()
trait T2
  fun g()
trait T3 is (T1 & T2)
class C1 is T1
  fun f() => None
class C3 is T3
  fun f() => None
  fun g() => None
interface Test
  fun z(c1: C1, c3: C3, t1: T1, t2: T2, t3: T3)