interface I
  fun f1() ? => error
  fun f2() ? => f1()