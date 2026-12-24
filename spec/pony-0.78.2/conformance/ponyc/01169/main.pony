primitive P1
primitive Foo
  fun apply(x: (Bool | P1)): U32 =>
    match x
    | true => 1
    | false => 0
    | P1 => 2
    end