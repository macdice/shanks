// path: binop/2 token TK_GE
actor Main
  new create(env: Env) =>
    let x: None = None
    x >= x
