// path: binop/2 token TK_EQ_TILDE
actor Main
  new create(env: Env) =>
    let x: None = None
    x ==~ x
