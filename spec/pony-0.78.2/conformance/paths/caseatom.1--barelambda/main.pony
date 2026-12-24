// path: caseatom/1 rule barelambda
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | @{ ( ) => x } end
