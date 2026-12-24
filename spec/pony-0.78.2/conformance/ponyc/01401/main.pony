primitive Foo
  fun partial() ? => error
  fun apply() ? =>
    let fn = this~partial()
    fn()?