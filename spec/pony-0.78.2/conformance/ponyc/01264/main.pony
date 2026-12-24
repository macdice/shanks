trait T1
  fun f()
trait T2
  fun g()
trait T3 is (T1 & T2)
class C1 is T1
  fun f() => None
class C2 is T2
  fun g() => None
class C3 is T3
  fun f() => None
  fun g() => None
interface Test
  fun z(c1: C1, c2: C2, c3: C3,
    t1: T1, t2: T2,
    c1or2: (C1 | C2), t1or2: (T1 | T2))