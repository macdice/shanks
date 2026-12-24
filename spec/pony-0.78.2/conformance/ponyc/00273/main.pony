class Y
class X
  fun ref mutateme() => None
actor Main
  new create(env: Env) =>
    let x: X ref = X
    x.mutateme()
