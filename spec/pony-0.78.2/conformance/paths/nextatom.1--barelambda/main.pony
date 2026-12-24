// path: nextatom/1 rule barelambda
actor Main
  new create(env: Env) =>
    let x: None = None
    x @{ ( ) => x }
