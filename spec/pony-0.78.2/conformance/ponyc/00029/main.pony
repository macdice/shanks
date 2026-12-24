class Callable
  fun apply(x: Array[U8] val) => None
primitive Foo
  fun apply() =>
    let f = Callable
    f(where x = [as U8: 1])