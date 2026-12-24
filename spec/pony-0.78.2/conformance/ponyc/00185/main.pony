class C
  new create(n: U8) => None
actor Main
  new create(env: Env) =>
    try let x: C = C(error) end