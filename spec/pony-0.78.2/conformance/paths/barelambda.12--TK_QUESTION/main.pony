// path: barelambda/12 token TK_QUESTION
actor Main
  new create(env: Env) =>
    let x: None = None
    @{ ( ) ? => x }
