class Foo
  fun other(): Foo ? => error
  fun apply(): Foo ? =>
    apply()?.other()?