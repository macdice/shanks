class Foo
  embed _a: Array[U32] = []
  fun ref push(x: U32) => _a.push(x)