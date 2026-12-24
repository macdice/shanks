// path: nextterm/1 rule ifdef
actor Main
  new create(env: Env) =>
    let x: None = None
    x ifdef x then x end
