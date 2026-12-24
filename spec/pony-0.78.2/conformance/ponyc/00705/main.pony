class C
  fun \noalloc\ make(): String =>
    String

actor Main
  new create(env: Env) =>
    C.make()