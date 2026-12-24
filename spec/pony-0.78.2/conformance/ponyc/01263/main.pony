trait T1
  fun f()
trait T2
  fun g()
primitive P1
primitive P2 is T2
  fun g() => None
interface Test
  fun z(p1: P1, p2: P2, t1: T1 box, t2: T2 box)