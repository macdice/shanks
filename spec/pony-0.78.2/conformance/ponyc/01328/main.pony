class A[X, Y: X]
  fun foo(x: X) =>
    let y: Y = consume x
actor Main
  new create(env: Env) => None
