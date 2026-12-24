class Y
class X
  fun val shareme() => None
actor Main
  new create(env: Env) =>
    let x: X box = X
    x.shareme()
