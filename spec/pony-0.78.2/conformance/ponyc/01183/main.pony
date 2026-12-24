primitive P1
primitive P2
primitive P3 fun eq(that: P3): Bool => this isnt that
primitive Foo
  fun apply(p: (P1 | P2 | P3)): Bool =>
    match p
    | P1 | P2 => false
    | P3 => true
    end