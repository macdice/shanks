trait Qux
class Bar is Qux
class Baz is Qux
primitive Foo
  fun apply(p: (Bar | Baz)): String =>
    match p
    | let q: Qux => "qux"
    | let b: Bar => "bar"
    end