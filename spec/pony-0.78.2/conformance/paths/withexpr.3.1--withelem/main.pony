// path: withexpr/3/1 rule withelem
actor Main
  new create(env: Env) =>
    let x: None = None
    with y = x , y = x do x end
