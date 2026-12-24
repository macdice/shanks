// path: recover/2 annotate present
actor Main
  new create(env: Env) =>
    let x: None = None
    recover \ x \ x end
