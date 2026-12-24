primitive P1
primitive P2
primitive P3
primitive Foo
  fun apply(t: (P1 | P2 | P3)): Bool =>
    match t
    | P1 | P2 => false
    | P3 => true
    end