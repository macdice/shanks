class Inner
  fun apply(key: USize, value: Array[U8] val) => None
class Outer
  let update: Inner = Inner
primitive Foo
  fun apply() =>
    let o = Outer
    o(0) = [as U8: 1]