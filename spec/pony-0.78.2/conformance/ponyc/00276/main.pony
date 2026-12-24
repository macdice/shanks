class Y
class X
  fun val shareme() => None
actor Main
  new create(env: Env) =>
    let x: X ref = X
    x.shareme()
