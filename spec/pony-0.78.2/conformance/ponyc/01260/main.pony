interface I1
  fun f()
interface I1b
  fun f()
interface I2
  fun g()
interface I3 is (I1 & I2)
interface Test
  fun z(i1: I1, i1b: I1b, i3: I3)