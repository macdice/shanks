interface I1
interface I2
type T1000 is (I1 | I2)

class X1 is T1000

actor Main
  new create(e: Env) =>
    None