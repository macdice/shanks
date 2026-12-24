trait T
class C1 is T
class C2 is T
class C3 is T
primitive Foo
  fun apply(): Array[T] iso^ =>
    recover
      let c1: C1 = C1
      let c2: C2 = C2
      let c3: C3 = C3
      [c1; c2; c3]
    end