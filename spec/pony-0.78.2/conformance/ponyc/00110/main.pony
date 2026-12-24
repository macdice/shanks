actor Act[A: Any val]
  new create[B: Any val = U8](a: A, b: B) => None
actor Main
  new create(env: Env) =>
    let y = Act[String].create("x", U8(1))
    Act[String].create("x", U8(1)) is y