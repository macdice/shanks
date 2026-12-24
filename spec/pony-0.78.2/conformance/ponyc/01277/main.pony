trait T1
  fun f()
trait T2
  fun g()
interface I1
  fun f()
interface I1b
  fun f()
interface I2
  fun g()
class C1 is T1
  fun f() => None
class C2 is T2
  fun g() => None
interface Test
  fun z(c1: C1, c2: C2, i1: I1, i1b: I1b, i2: I2, t1: T1, t2: T2)