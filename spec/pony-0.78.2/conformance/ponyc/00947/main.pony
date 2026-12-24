type WrapA[T] is (None | Array[T])
type WrapB[T] is (String | Array[T])
type X is (WrapA[X] | WrapB[X])
actor Main
  new create(env: Env) =>
    None