trait T1
  fun f()
trait T2
  fun g()
trait T3
  fun h()
interface I1
  fun f()
interface I2
  fun g()
class C1 is T1
  fun f() => None
class C2
class C3 is (T1 & T2)
  fun f() => None
  fun g() => None
interface Test
  fun z(c1: C1, c2: C2, c3: C3, i1: I1, i2: I2, t1: T1, t2: T2, t3: T3,
    c1or2: (C1 | C2), c1ort2: (C1 | T2), t1and2: (T1 & T2))