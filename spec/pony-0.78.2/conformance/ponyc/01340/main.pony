class Foo[A: Any val]
  let _a: A
  new create(a: A) => _a = a
  fun get(): A => _a
primitive Bar
  fun apply() =>
    Foo.get()
