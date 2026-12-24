interface Equatable[T]
  fun eq(that: T): Bool => this is that
primitive T1 is Equatable[Choices]
primitive T2 is Equatable[Choices]
primitive T3 is Equatable[Choices]

type Choices is ( T1 | T2 | T3 )

primitive Foo
  fun apply(p: Choices): String =>
    match \exhaustive\ p
    | T1 => "t1"
    | T2 => "t2"
    | T3 => "t3"
    else
      "other"
    end