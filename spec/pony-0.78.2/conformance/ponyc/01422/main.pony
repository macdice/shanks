trait T1
  fun f1() ? => error
  fun f2() ? => f1()?
trait T2 is T1
class C is T2