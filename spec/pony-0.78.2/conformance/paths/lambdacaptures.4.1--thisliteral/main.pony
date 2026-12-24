// path: lambdacaptures/4/1 rule thisliteral
actor Main
  new create(env: Env) =>
    let x: None = None
    @{ ( ) ( x , this ) => x }
