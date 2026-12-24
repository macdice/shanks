// path: binop/2 token TK_GE_TILDE
actor Main
  new create(env: Env) =>
    let x: None = None
    x >=~ x
