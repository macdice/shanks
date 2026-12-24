class Y
class X
  fun ref mutateme() => None
actor Main
  new create(env: Env) =>
    let x: X val = recover X end
    x.mutateme()
