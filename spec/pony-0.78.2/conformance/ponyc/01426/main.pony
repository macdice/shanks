primitive Bar
  new create() => None
  fun apply() => None
primitive Foo
  fun apply() =>
    let bar = Bar
    bar()