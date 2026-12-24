class A
actor Main
  new create(env: Env) =>
    let opaque : A tag = A
    let not_opaque : A iso = reveal[A tag, A iso](opaque)
  fun reveal[X: Y!, Y: A iso](x: X) : A iso^ =>
    consume x
