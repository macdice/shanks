type Inner[T] is (None | Array[T])
type Outer[T] is Inner[T]
type X is Outer[X]
actor Main
  new create(env: Env) =>
    None