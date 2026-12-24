// path: elseif/8 rule elseif
actor Main
  new create(env: Env) =>
    let x: None = None
    if x then x elseif x then x elseif x then x end
