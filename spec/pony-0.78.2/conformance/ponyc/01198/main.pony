class C1
  fun eq(that: C1 box): Bool => that is this
primitive Foo
  fun apply(c': (C1 | None)) =>
    let compare: (C1 | None) = C1
    match c'
    | compare => true
    | let c: (C1 | None) => false    end