// path: with/2 annotate present
actor Main
  new create(env: Env) =>
    let x: None = None
    with \ x \ y = x do x end
