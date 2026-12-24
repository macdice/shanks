// path: caseexpr/5 rule absent
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | end
