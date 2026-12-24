primitive Foo
  fun apply(p: (String | None)): U8 =>
    match p
    | let s: String => U8(1)
    | None => U8(0)
    else
      U8(2)
    end