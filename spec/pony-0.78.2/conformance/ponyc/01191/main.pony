trait Qux
class Bar is Qux
class Baz is Qux
primitive Foo
  fun apply(p: (Bar | Baz)): String =>
    match p
    | let q: Qux => "qux"
    | let b1: Bar => "bar"
    | let b2: Baz => "baz"
    end