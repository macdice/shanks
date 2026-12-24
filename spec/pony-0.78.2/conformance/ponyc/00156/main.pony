primitive Foo
  fun bar(x: U32): U32 => x
actor Main
  new create(env: Env) =>
    repeat 1 until true
    else Foo.bar(true) end