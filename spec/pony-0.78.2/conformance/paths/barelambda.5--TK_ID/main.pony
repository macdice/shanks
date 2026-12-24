// path: barelambda/5 token TK_ID
actor Main
  new create(env: Env) =>
    let x: None = None
    @{ apply ( ) => x }
