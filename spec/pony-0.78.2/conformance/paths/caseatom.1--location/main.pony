// path: caseatom/1 rule location
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | __loc end
