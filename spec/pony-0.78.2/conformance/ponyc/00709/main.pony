use @pony_os_errno[I32]()

class Helper
  fun get_errno(): I32 =>
    @pony_os_errno()

class C
  fun \noalloc\ go(h: Helper): I32 =>
    h.get_errno()

actor Main
  new create(env: Env) =>
    C.go(Helper)