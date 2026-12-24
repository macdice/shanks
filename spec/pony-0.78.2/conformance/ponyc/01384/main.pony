primitive Foo
  fun partial() ? => error
  fun apply() =>
    try partial()? end