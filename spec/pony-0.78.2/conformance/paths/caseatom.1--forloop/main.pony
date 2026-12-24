// path: caseatom/1 rule forloop
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | for y in x do x end end
