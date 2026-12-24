class C
  new create(i: U32) => None
  fun eq(that: C): Bool => false
primitive Foo
  fun apply(c: (C | None)) =>
    match c
    | C(_) => None
    end