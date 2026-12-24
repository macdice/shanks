class Helper
  fun \noalloc\ pure(): U32 => 42

class C
  fun \noalloc\ go(h: Helper): U32 =>
    h.pure()

actor Main
  new create(env: Env) =>
    C.go(Helper)