actor Act[A: Any val]
  new create[B: Any val](a: A, b: B) => None
actor Main
  new create(env: Env) =>
    let y = Act[String].create[U8]("x", U8(1))
    Act[String].create[U8]("x", U8(1)) is y