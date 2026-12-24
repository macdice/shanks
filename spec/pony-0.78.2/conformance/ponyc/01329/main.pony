class A[X, Y: X]
  var f: A[X, Y] = A[X, Y]
actor Main
  new create(env: Env) => None
