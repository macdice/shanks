class Foo
  fun m() =>
    ifdef debug then
      compile_error "Reason"
    end