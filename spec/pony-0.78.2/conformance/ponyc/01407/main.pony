class Foo
  new create[A: Any val](x: A) ? => error
primitive Bar
  fun apply() ? =>
    Foo.create[U32](42)