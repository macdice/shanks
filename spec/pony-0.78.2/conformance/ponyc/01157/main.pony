trait T1
trait T2
trait T3
primitive Foo
  fun apply(t': (T1 | T2 | (T3, Bool))): Bool =>
    match t'
    | let t: T1 => true
    | let _: T2 => false
    | (let t: T3, let _: Bool) => true
    end