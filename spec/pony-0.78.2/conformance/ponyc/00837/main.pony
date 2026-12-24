class Foo
  fun m() =>
    ifdef debug then
      let x = 3
      compile_error "Reason"
    end