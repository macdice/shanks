// path: caseatom/1 rule thisliteral
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | this end
