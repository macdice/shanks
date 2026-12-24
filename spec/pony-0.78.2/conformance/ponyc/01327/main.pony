class A[X, Y: X, Z: Y]
  fun foo(z: Z) =>
    let x: X = consume z
actor Main
  new create(env: Env) => None
