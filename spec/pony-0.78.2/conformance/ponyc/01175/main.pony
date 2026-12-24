primitive Foo
  fun apply(x: ((String, U64), Bool)): Bool =>
    match x
    | ((_, _), true) => true
    | ((_, _), false) => false
    end