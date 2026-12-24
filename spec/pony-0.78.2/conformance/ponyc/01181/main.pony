type MyBool is Bool
primitive Foo
  fun apply(x: (String, MyBool)): Bool =>
    match x
    | (_, true) => true
    | (_, false) => false
    end