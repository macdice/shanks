class Y
class X
  var y: Y val = Y
actor Main
  new create(env: Env) =>
    let x: X iso = recover X end
    let y: Y val = Y
    x.y = y
