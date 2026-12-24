primitive Foo
  fun apply(x: (String, Bool)): Bool =>
    match x
    | (_, true) if false => true
    | (_, true) => true
    | (_, false) => false
    end