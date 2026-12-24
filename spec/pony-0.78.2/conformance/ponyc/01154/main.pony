trait T1
trait T2 fun gt(u: U8): Bool
trait T3 fun gt(u: U8): Bool
primitive Foo
  fun apply(t': (T1 | T2 | T3)): Bool =>
    match t'
    | let t: T1 => true
    | let t: T2 if t > 0 => false
    | let t: T2 => true
    | let t: T3 if t > 0 => false
    | let t: T3 => true
    end