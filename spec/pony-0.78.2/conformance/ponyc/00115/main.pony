class C
class D
actor Main
  new create(env: Env) =>
    let c: C = C
    let d: D = D
    if c isnt d then None end