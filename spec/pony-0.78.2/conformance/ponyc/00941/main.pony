type A is (Array[B] | None)
type B is (Array[C] | None)
type C is (Array[A] | None)
actor Main
  new create(env: Env) =>
    None