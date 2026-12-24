class C1
  fun apply(x: Array[U8] val) => None
class C2
  fun apply(x: Array[U8] val) => None
primitive Foo
  fun apply() =>
    let f: (C1 | C2) = C1
    f(where x = [as U8: 1])