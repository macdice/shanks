class A
actor Main
  new create(env: Env) => None
  fun reveal[X: Y!, Y: A trn](x: X) : A trn^ =>
    consume x
