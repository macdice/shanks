interface I1
  fun f()
interface I2
  fun g()
interface I3
  fun f()
  fun g()
class C1
  fun f() => None
class C3
  fun f() => None
  fun g() => None
interface Z
  fun z(c1: C1, c3: C3, i1: I1, i2: I2, i3: I3)