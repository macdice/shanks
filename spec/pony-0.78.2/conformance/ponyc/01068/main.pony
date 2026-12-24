class Generic[A]
  fun doit(a: A) =>
    let x: (A & A) = consume a
actor Main
  new create(env: Env) =>
    None
