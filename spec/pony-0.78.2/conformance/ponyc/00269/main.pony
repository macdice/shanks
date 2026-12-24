class Y
class X
  var y: Y = Y
actor Main
  new create(env: Env) =>
    let x: X box = X
    x.y = Y
