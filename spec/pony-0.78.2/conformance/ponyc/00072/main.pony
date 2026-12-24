class C
  new create(key: String) => None
primitive Foo
  fun apply(c: (C | None)) =>
    match c
    | C => None
    end