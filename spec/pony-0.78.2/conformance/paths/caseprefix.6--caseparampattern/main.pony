// path: caseprefix/6 rule caseparampattern
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | not x end
