// path: lambdacaptures/4/1 rule lambdacapture
actor Main
  new create(env: Env) =>
    let x: None = None
    @{ ( ) ( x , x ) => x }
