class NoApply
primitive Foo
  fun apply() =>
    let f = NoApply
    f(where x = [as U8: 1])