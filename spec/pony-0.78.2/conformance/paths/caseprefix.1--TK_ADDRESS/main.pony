// path: caseprefix/1 token TK_ADDRESS
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | addressof x end
