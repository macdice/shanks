trait T
class C
actor Main
  new create(env: Env) =>
    let c: C = C
    let t: (T | None) = None
    if c is t then None end