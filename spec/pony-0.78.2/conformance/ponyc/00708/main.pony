actor A
  var _x: U32 = 0
  be \noalloc\ bump(v: U32) =>
    _x = v

actor Main
  new create(env: Env) =>
    A.bump(1)