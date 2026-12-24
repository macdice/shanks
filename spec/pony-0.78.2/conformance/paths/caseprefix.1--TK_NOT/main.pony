// path: caseprefix/1 token TK_NOT
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | not x end
