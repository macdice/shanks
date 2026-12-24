interface Settable
  fun ref apply(v: U32): None

class C
  fun \noalloc\ go(s: Settable) =>
    s.>apply(1).>apply(2)

actor Main
  new create(env: Env) => None