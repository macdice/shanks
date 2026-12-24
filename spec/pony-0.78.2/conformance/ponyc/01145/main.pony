primitive P[A: Any val]
  fun @bare_fun(): U32 => 42
actor Main
  new create(env: Env) =>
    let f = P[U8]~bare_fun()