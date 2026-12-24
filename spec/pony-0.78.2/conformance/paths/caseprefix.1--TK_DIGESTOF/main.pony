// path: caseprefix/1 token TK_DIGESTOF
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | digestof x end
