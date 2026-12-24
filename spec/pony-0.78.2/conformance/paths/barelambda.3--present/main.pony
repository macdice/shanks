// path: barelambda/3 annotate present
actor Main
  new create(env: Env) =>
    let x: None = None
    @{ \ x \ ( ) => x }
