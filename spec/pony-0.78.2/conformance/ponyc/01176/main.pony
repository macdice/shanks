primitive Foo
  fun apply(x: (Bool, Bool)): U32 =>
    match x
    | (true, true) => 1
    | (true, false) => 2
    | (false, true) => 3
    | (false, false) => 4
    end