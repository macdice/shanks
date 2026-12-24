trait T1
  fun f1() ? => error
trait T2 is T1
  fun f2() ? => f1()