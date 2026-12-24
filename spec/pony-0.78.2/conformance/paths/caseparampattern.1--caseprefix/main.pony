// path: caseparampattern/1 rule caseprefix
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | not x end
