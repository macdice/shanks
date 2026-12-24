// path: binop/2 token TK_LT
actor Main
  new create(env: Env) =>
    let x: None = None
    x < x
