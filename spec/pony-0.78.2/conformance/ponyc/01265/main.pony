interface I1
  fun f()
interface I2
  fun g()
interface I3
  fun f()
  fun g()
interface Test
  fun z(i1: I1, i2: I2, i3: I3,
    i1and2: (I1 & I2))