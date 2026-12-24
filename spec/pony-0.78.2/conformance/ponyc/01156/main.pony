trait T1
trait T2 fun eq(other: T3): Bool
trait T3 fun eq(other: T3): Bool
primitive Foo
  fun apply(t': (T1 | T2 | T3), t2: T2, t3: T3): Bool =>
    match t'
    | let t: T1 => true
    | t2 => false
    | let t: T2 => true
    | t3 => false
    | let t: T3 => true
    end