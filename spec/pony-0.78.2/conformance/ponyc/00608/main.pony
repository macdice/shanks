trait T1
  fun f()
trait T2
  fun g()
interface I1
  fun f()
interface I2
  fun g()
class C1 is T1
  fun f() => None
class C2
interface Test
  fun z(c1: C1, c2: C2, i1: I1, i2: I2, t1: T1, t2: T2)