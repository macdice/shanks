use @foo[S]()
struct S
  fun get(): U8 ? => error
primitive Foo
  fun apply(): U8 ? =>
    @foo().get()?