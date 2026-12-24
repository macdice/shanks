// path: elseifdef/9 rule absent
actor Main
  new create(env: Env) =>
    let x: None = None
    ifdef x then x elseif x then x end
