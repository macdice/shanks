// path: nextprefix/1 token TK_DIGESTOF
actor Main
  new create(env: Env) =>
    let x: None = None
    x digestof x
