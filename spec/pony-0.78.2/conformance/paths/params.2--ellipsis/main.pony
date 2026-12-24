// path: params/2 rule ellipsis
actor Main
  new create(env: Env) =>
    let x: None = None
    object fun m ( ... ) end
