class NoApply
primitive Foo
  fun apply() =>
    let f = NoApply
    f([as U8: 1])