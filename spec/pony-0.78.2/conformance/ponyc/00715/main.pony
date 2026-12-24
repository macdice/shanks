interface I1
  fun i1()
interface I2
  fun i2()
type T1000 is (I1 | I2)

actor Main
  new create(e: Env) =>
    object is T1000 end