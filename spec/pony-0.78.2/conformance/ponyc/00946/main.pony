type Wrap[T] is (None | Array[T])
type X is Wrap[X]
actor Main
  new create(env: Env) =>
    None