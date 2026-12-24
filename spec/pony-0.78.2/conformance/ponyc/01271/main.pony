interface I
  fun foo(): U32
class WrongFoo
  fun foo(): U64 => 1
class RightFoo
  fun foo(): U32 => 1
interface Test
  fun z(i: I,
    wrong_only: (WrongFoo & RightFoo),
    wrong_no_right: (WrongFoo & WrongFoo))