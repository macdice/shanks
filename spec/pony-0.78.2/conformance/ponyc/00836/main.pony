class Foo
  fun m() =>
    ifdef debug then
      compile_error 34
    end