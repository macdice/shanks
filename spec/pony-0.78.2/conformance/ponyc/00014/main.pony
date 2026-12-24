trait iso T
class iso C1 is T
class iso C2 is T
class iso C3 is T
primitive Foo
  fun apply(): Array[T] =>
    let c1: C1 = C1
    let c2: C2 = C2
    let c3: C3 = C3
    [as T: c1; c2; c3]