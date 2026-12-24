interface I1
  fun i1()
interface I2
  fun i2()

class X1 is (I1 | I2)

actor Main
  new create(e: Env) =>
    None
