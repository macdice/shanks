primitive Foo
  fun bar(x: U32): U32 => x
actor Main
  new create(env: Env) =>
    try 1 else Foo.bar(true) end