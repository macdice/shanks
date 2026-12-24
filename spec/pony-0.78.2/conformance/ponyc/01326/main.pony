class B[X, Y: X]
class A[X, Y: X]
  var f: B[X, Y] = B[X, Y]
actor Main
  new create(env: Env) => None
