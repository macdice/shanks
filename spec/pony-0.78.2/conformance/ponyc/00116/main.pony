class C
actor A
actor Main
  new create(env: Env) =>
    let c: C = C
    let a: A = A
    if c is a then None end