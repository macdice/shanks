class C
class D
class Holder
  let c: C = C
  let d: D = D
  fun ref check(): Bool => c is d
actor Main
  new create(env: Env) => None