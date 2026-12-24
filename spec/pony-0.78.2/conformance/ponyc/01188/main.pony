primitive P1
primitive P2
primitive P3
primitive Foo
  fun apply(p': (P1 | P2 | P3)): Bool =>
    match p'
    | (let p: P1) => true
    | (let p: (P2 | P3)) => false
    end