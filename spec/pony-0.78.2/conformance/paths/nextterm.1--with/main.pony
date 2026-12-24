// path: nextterm/1 rule with
actor Main
  new create(env: Env) =>
    let x: None = None
    x with y = x do x end
