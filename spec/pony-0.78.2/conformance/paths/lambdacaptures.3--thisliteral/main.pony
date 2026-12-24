// path: lambdacaptures/3 rule thisliteral
actor Main
  new create(env: Env) =>
    let x: None = None
    @{ ( ) ( this ) => x }
