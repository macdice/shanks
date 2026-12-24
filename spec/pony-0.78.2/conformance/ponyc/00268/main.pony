class Y
class X
  var y: Y = Y
actor Main
  new create(env: Env) =>
    let x: X val = recover X end
    x.y = Y
