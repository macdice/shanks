type Wrap[T] is (None | Array[T])
type A is Wrap[B]
type B is Wrap[A]
actor Main
  new create(env: Env) =>
    None