class A
actor Main
  new create(env: Env) => None
  fun reveal[X: A iso^](x: X): None =>
    None
