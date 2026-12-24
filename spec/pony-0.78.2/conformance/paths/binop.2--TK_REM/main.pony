// path: binop/2 token TK_REM
actor Main
  new create(env: Env) =>
    let x: None = None
    x % x
