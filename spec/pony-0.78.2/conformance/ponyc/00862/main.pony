class C
  new safe(x: U8) => None
  new risky(x: U8) ? => error
actor Main
  new create(env: Env) =>
    C.safe(0)
    try C.risky(0)? end