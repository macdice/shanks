class val X
trait T
  fun f(): Any val
class C is T
  fun f(): (X, USize) => (X, 0)
actor Main
  new create(env: Env) =>
    let t: T = C
    t.f()