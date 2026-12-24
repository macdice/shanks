use @pony_os_errno[I32]()

class C
  fun \noalloc\ check(): I32 =>
    @pony_os_errno()

actor Main
  new create(env: Env) => None