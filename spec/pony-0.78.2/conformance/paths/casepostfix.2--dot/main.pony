// path: casepostfix/2 seq dot
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | x . string end
