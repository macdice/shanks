trait T1
  fun f(): U32
trait T2
  fun f(): U32 =>
    let x: U32 = 1
    x
class C is (T1 & T2)
