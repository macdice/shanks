class Foo
  fun non_partial[A: Any val](x: A): A => x
  fun apply() =>
    non_partial[U32](42)?