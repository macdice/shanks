interface I
  fun foo(): U32
  fun bar(): U32
class HasFoo
  fun foo(): U32 => 1
class HasBar
  fun bar(): U32 => 2
interface Test
  fun z(i: I, i_box: I box,
    foobar: (HasFoo & HasBar),
    foobar_tag: (HasFoo tag & HasBar tag))