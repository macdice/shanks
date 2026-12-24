trait T[A]
 fun foo(x: A): A =>
   consume x
class Baz is T[U32]
 fun bar(): U32 => foo(U32(0))
