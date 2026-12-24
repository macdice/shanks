class C1
  fun f() ? => error
class C2
  fun f() => None
actor Main
  new create(env: Env) =>
    let c1: C1 = C1
    let c2: C2 = C2
    try c1.f()? end
    c2.f()