class A
class B
  var f: (A | None) = None
actor Main
  new create(env: Env) =>
    let l = B
    l.f = A