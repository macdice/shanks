class C
actor Main
  new create(env: Env) =>
    let c: C = C
    let u: (C | None) = C
    if c is u then None end