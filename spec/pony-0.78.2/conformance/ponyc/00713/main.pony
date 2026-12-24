interface I1
  fun i1()
interface I2
  fun i2()

actor Main
  new create(e: Env) =>
    let obj = object is (I1 | I2) end