interface Computable
  fun \noalloc\ compute(): U32

actor Main
  new create(env: Env) => None