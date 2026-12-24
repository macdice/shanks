class Foo
  fun m() =>
    ifdef debug then
      let x = 3
    else
      compile_error "Reason"
    end