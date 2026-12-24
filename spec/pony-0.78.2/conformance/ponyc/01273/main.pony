trait T1
  fun f()
trait T2
  fun g()
class C1 is T1
  fun f() => None
class C2 is T2
  fun g() => None
interface Test
  fun z(c1: C1, c2: C2, t1: T1, t2: T2,
    c1c2: (C1, C2), t1t1: (T1, T1), t1t2: (T1, T2), t2t1: (T2, T1))