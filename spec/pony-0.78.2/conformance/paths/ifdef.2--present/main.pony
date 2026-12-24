// path: ifdef/2 annotate present
actor Main
  new create(env: Env) =>
    let x: None = None
    ifdef \ x \ x then x end
