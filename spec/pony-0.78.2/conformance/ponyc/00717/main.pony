interface I1
  fun i1()
interface I2
  fun i2()
trait TR1
type T1 is (I1 | I2)

actor Main
  new create(e: Env) =>
    let obj = object is (TR1 & T1)end