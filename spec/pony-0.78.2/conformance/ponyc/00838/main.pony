class Foo
  fun m() =>
    ifdef debug then
      compile_error "Reason"
      let x = 3
    end