trait T1
trait T2
trait T3 fun eq(other: T3): Bool
primitive Foo
  fun apply(t': (T1 | T2 | T3), t3: T3): Bool =>
    match t'
    | let t: T1 => true
    | let t: T2 => false
    | t3 => false
    end