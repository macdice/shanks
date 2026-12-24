class Foo
  fun partial[A: Any val = U32](x: A): A ? => error
  fun apply() ? =>
    partial(U32(42))