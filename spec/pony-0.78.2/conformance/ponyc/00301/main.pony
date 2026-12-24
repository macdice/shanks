type T is (U8 | U8)
actor Main
  new create(env: Env) =>
    let i = I
    for m in i do
      None
    end
class ref I is Iterator[T]
  new create() => None
  fun ref has_next(): Bool => false
  fun ref next(): T ? => error