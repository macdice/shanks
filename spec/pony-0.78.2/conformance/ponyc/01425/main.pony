primitive A
primitive B
primitive Foo
  fun apply[X: (A|B)]() =>
    iftype X <: A then
      error
    end
