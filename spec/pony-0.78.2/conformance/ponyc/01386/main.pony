primitive Foo
  fun partial() ? => error
  fun apply() =>
    try this.>partial()? end