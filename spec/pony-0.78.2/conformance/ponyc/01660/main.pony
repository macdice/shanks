class C
type CA is C
actor Main
  new create(env: Env) =>
    let c: C = C
    let ca: CA = C
    if c is ca then None end