primitive Foo
  fun apply(b: Bool): U32 =>
    match b
    | true => 1
    | false => 0
    else
      2
    end