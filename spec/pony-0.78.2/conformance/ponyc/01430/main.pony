class val Bar
  new val create() => None
  fun val add(other: Bar): Bar => this
primitive Foo
  fun apply(): Bar =>
    Bar + Bar