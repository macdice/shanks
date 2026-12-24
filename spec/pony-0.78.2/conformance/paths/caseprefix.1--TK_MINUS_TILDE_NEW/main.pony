// path: caseprefix/1 token TK_MINUS_TILDE_NEW
actor Main
  new create(env: Env) =>
    let x: None = None
    match x |
-~ x end
