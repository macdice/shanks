interface Equatable[T]
  fun eq(that: T): Bool => this is that
primitive X is Equatable[Dimension]
primitive Y is Equatable[Dimension]
primitive Z is Equatable[Dimension]

type Dimension is ( X | Y | Z )

primitive Foo
  fun apply(p: Dimension) =>
    let s: String =
      match p
      | X => "x"
      | Y => "y"
      | Z => "z"
      end