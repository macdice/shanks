// path: binop/2 token TK_MULTIPLY_TILDE
actor Main
  new create(env: Env) =>
    let x: None = None
    x *~ x
