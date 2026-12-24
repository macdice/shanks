trait T
class C is T
primitive Foo
  fun bar(x: U32): U32 => x
actor Main
  new create(env: Env) =>
    _test[C]()
  fun _test[A: T]() =>
    iftype A <: C then 1
    else Foo.bar(true) end