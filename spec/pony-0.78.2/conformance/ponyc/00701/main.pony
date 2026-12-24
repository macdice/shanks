interface Runnable
  fun run(): U32

class C
  fun go(r: Runnable): U32 =>
    r.run()

actor Main
  new create(env: Env) => None