trait T1
  fun f(): U32 => 1
trait T2
  fun f(): U32 => 2
trait T3
  fun f(): U32 => 3
trait T12 is (T1 & T2)
class C is (T12 & T3)