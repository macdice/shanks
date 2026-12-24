primitive Foo
  fun apply(x: (Bool, Bool)): U32 =>
    match x
    | (true, true) => 1
    | (false, false) => 2
    end