trait T1
  fun f()
trait T2
  fun g()
trait T3[A: T3[A]]
  fun h()
class C1 is T1
  fun f() => None
class C2
interface Test
  fun z[A1: C2 ref, A2: T1 ref, A3: T2 ref, A4: T2 box,
    A5: (T1 ref | T2 ref), A6: (T3[A6] ref & (C1 ref | C2 ref))]
    (c1: C1, c2: C2, t1: T1, t2: T2,
    ac2: A1, at1: A2, at2: A3, at2box: A4, aunion: A5, aisect: A6)