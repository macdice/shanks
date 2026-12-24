class C
  fun \noalloc\ go(f: @{(U32): U32}): U32 =>
    f(42)

actor Main
  new create(env: Env) => None