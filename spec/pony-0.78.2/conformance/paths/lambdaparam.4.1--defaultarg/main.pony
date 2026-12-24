// path: lambdaparam/4/1 rule defaultarg
actor Main
  new create(env: Env) =>
    let x: None = None
    @{ ( p = x ) => x }
