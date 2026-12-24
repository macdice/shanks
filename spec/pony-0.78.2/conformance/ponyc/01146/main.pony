primitive P
  fun @bare_fun(): U32 => 42
type Q is P
actor Main
  new create(env: Env) =>
    let f = Q~bare_fun()