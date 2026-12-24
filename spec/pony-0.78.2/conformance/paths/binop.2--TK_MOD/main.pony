// path: binop/2 token TK_MOD
actor Main
  new create(env: Env) =>
    let x: None = None
    x %% x
