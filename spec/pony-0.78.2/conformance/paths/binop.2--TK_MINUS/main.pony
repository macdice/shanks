// path: binop/2 token TK_MINUS
actor Main
  new create(env: Env) =>
    let x: None = None
    x - x
