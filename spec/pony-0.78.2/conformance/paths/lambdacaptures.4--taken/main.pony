// path: lambdacaptures/4 while taken
actor Main
  new create(env: Env) =>
    let x: None = None
    @{ ( ) ( x , x ) => x }
