primitive Foo
  fun apply(x: (Bool, String)): Bool =>
    match x
    | (true, _) => true
    | (false, _) => false
    end