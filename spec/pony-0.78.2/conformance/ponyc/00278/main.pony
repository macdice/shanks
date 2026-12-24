class Y
class X
  var y: Y box = Y
actor Main
  new create(env: Env) =>
    let x: X iso = recover X end
    let y: Y box = Y
    x.y = y
