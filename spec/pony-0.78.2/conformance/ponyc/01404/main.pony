class Foo
  fun partial[A: Any val](x: A): A ? => error
  fun apply() ? =>
    partial[U32](42)