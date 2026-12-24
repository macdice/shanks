// path: elseif/4 annotate present
actor Main
  new create(env: Env) =>
    let x: None = None
    if x then x elseif \ x \ x then x end
