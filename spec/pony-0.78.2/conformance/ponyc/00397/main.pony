trait Gettable
  fun get(): U32
primitive Prim is Gettable
  fun get(): U32 => 0
class Generic[A: Gettable val]
  let _value: A
  new val create(value: A) =>
    _value = value
  fun get(): U32 =>
    _value.get()
class Foo
  fun _final() =>
    Generic[Prim](Prim).get()