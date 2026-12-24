struct \packed\ Foo
  var a: U8 = 0
  var b: U32 = 0
actor Main
  new create(env: Env) =>
    Foo