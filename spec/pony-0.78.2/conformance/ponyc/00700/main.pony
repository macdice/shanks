trait Runnable
  fun \noalloc\ run(): U32

class C
  fun \noalloc\ go(r: Runnable): U32 =>
    r.run()

actor Main
  new create(env: Env) => None