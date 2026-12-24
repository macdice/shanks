class Helper
  fun call_bare(f: @{(U32): U32}): U32 =>
    f(42)

class C
  fun \noalloc\ go(h: Helper, f: @{(U32): U32}): U32 =>
    h.call_bare(f)

actor Main
  new create(env: Env) =>
    C.go(Helper, @{(x: U32): U32 => x})