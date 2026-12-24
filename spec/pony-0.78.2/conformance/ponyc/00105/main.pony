primitive P
actor Main
  new create(env: Env) =>
    let x = P
    let y = x.create()
    x.create() is y