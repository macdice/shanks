interface I
  fun foo(): U32
  fun bar(): U32
  fun baz(): U32
class HasFoo
  fun foo(): U32 => 1
class HasBar
  fun bar(): U32 => 2
class HasBaz
  fun baz(): U32 => 3
interface Test
  fun z(i: I, foobarbaz: (HasFoo & HasBar & HasBaz))