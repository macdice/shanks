// path: caseatom/1 rule whileloop
actor Main
  new create(env: Env) =>
    let x: None = None
    match x | while x do x end end
