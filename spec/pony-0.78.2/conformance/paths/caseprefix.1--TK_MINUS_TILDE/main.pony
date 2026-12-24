// path: caseprefix/1 token TK_MINUS_TILDE
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | -~ x end
