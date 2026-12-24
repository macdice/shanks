primitive Foo
  fun apply(b: Bool): U32 =>
    match b
    | false => 0
    | true => 1
    end