primitive Foo
  fun apply(n: (U64 | U32 | U8)): Bool =>
    match n
    | U64(0) => false
    | U32(0) => true
    | U8(0) => false
    end