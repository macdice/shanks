type Wrap[T] is (None | Array[U64])
type X is Wrap[X]
actor Main
  new create(env: Env) =>
    None