trait Computable
  fun \noalloc\ compute(): U32

class Calculator is Computable
  fun \noalloc\ compute(): U32 => 42

actor Main
  new create(env: Env) => None