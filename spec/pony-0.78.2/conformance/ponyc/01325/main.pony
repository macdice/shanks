class A[X, Y: X]
  fun foo(y: Y) =>
    let x: X = consume y
actor Main
  new create(env: Env) => None
