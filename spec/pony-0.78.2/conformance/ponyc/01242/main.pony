trait T1
 new val create()
trait T2
primitive P is (T1 & T2)
trait T3[A: T1 val]
 fun foo(): A =>
   A
class Baz is T3[P]
 fun bar(): P => foo()
