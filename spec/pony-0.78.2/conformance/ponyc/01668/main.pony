trait val Bar
class Foo[A: Any val]
  fun foo(): U32 => U32(0)
  fun foo(): U64 iftype A <: Bar => U64(0)