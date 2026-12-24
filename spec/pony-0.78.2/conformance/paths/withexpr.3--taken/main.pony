// path: withexpr/3 while taken
actor Main
  new create(env: Env) =>
    let x: None = None
    with y = x , y = x do x end
