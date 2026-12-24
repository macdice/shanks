class C
  fun \noalloc\ fortytwo(): U32 => 42

actor Main
  new create(env: Env) =>
    C.fortytwo()