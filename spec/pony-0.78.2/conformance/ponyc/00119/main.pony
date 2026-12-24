class C
struct S
actor Main
  new create(env: Env) =>
    let c: C = C
    let s: S = S
    if c is s then None end