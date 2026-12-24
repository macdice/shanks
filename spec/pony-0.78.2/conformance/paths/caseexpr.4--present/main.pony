// path: caseexpr/4 annotate present
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | \ x \ end
