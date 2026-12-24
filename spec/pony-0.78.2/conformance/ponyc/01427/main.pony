primitive Bar
  new create() => None
  fun apply() ? => error
primitive Foo
  fun apply() ? =>
    let bar = Bar
    bar()?