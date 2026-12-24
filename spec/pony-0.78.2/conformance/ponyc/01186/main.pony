trait T1
trait T2
trait T3
primitive Foo
  fun apply(t': (T1 | T2 | T3)): Bool =>
    match t'
    | let t: T1 => return true
    | let t: T2 => return false
    | let t: T3 => return true
    end