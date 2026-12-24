// path: casepostfix/2 seq tilde
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | x ~ string end
