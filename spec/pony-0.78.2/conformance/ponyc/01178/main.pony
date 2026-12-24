primitive P1
primitive Foo
  fun apply(x: (String, (Bool | P1))): Bool =>
    match x
    | (_, true) => true
    | (_, false) => false
    | (_, let _: P1) => true
    end