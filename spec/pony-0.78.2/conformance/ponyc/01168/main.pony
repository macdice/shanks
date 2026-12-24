primitive Foo
  fun apply(b: (U32 | Bool)): (U32 | None) =>
    match b
    | true => 1
    | false => 0
    else
      None
    end
