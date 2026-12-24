class val Bar
  new val create() => None
  fun val add_partial(other: Bar): Bar ? => error
primitive Foo
  fun apply(): Bar ? =>
    Bar +? Bar