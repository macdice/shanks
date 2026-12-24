class C1 fun eq(that: C1): Bool => this is that
class C2 fun eq(that: C2): Bool => this is that
class C3 fun eq(that: C3): Bool => this is that
primitive Foo
  fun apply(c: (C1 | C2 | C3)): Bool =>
    match c
    | C1 | C2 => false
    | C3 => true
    end