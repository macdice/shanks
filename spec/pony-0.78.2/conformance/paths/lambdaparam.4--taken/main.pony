// path: lambdaparam/4 if taken
actor Main
  new create(env: Env) =>
    let x: None = None
    @{ ( p = x ) => x }
