primitive P[A]
primitive Foo
  fun apply(): (P[None], U8) =>
    if true then
      return (P, 0)
    end
    (P[None], 1)