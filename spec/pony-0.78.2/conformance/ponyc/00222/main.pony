class A
actor Main
  new create(env: Env) => None
  fun reveal[X: Y!, Y: Z, Z: A iso](x: X) : A iso^ =>
    consume x
