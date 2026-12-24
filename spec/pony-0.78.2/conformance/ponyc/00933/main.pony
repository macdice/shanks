type B is Array[C]
type C is (Array[B] | None)
actor Main
  new create(env: Env) =>
    None