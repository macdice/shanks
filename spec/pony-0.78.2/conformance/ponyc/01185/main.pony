primitive Foo
  fun apply(t: (U32, U32)): Bool =>
    match t
    | (0, 0) => true
    | (let c: U32, _) => c != 7
    end