type Wrap[T] is Array[T]
type X is Wrap[X]
actor Main
  new create(env: Env) =>
    None